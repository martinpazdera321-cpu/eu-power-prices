package power

import java.time.{Instant, ZoneId}
import java.time.format.DateTimeFormatter

// Turns results into text for the terminal
object Report:
  private val prague = ZoneId.of("Europe/Prague")
  private val hhmm = DateTimeFormatter.ofPattern("HH:mm")
  private def clock(i: Instant): String = i.atZone(prague).format(hhmm)

  def zone(zone: Zone, result: Either[FetchError, ZoneResult], battery: Battery): String = result match
    case Left(err) => s"== ${zone.label} (${zone.code}) ==\n  ERROR: ${err.message}"
    case Right(ZoneResult(s, plan)) =>
      val window = s.cheapestWindow.fold("n/a") { w =>
        f"${clock(w.start)}-${clock(w.end)} (avg ${w.avgPrice}%.2f EUR/MWh)"
      }
      f"""== ${zone.label} (${zone.code}) ==
         |  Average:              ${s.avg}%.2f EUR/MWh
         |  Cheapest slot:        ${s.min.eurPerMwh}%.2f EUR/MWh at ${clock(s.min.time)}
         |  Highest slot:         ${s.max.eurPerMwh}%.2f EUR/MWh at ${clock(s.max.time)}
         |  Negative-price slots: ${s.negativeCount}
         |  Cheapest 3h window:   $window
         |${batteryReport(plan, battery)}""".stripMargin

  private def batteryReport(plan: Option[BatteryPlan], b: Battery): String =
    val header = f"  Battery ${b.capacityMwh}%.1f MWh / ${b.powerMw}%.1f MW, ${b.roundTripEfficiency * 100}%.0f%% round-trip:"
    plan match
      case None => s"$header no plan (not enough data)"
      case Some(p) if p.blocks.isEmpty => s"$header stay idle, no profitable trade today"
      case Some(p) =>
        val lines = p.blocks.map { blk =>
          val verb = if blk.action == Action.Charge then "Charge   " else "Discharge"
          s"    $verb ${clock(blk.start)}-${clock(blk.end)}"
        }
        (f"$header profit ${p.profitEur}%.2f EUR" :: lines).mkString("\n") + "\n" + chart(p)

  def bestBatteryZone(profits: List[(Zone, Double)]): String =
    profits.maxByOption(_._2) match
      case Some((z, p)) => f"Best zone for the battery today: ${z.code} (${p}%.2f EUR)"
      case None         => "Best zone for the battery today: n/a"

  // Price spread between the most expensive and cheapest zone (by average)
  def spread(avgs: List[(Zone, Double)]): String =
    if avgs.size < 2 then "Spread: not enough zones with data"
    else
      val (hiZone, hi) = avgs.maxBy(_._2)
      val (loZone, lo) = avgs.minBy(_._2)
      f"Spread: ${hi - lo}%.2f EUR/MWh (most expensive ${hiZone.code}, cheapest ${loZone.code})"

  // One line per zone after `collect`
  def collected(zone: Zone, result: Either[String, Int], file: java.nio.file.Path): String =
    result match
      case Right(n)  => s"  ${zone.code}: downloaded $n slots -> $file"
      case Left(err) => s"  ${zone.code}: ERROR $err (months before this one were saved)"

  // What is on disk, per zone
  def coverage(stored: List[(Zone, Either[String, List[Slot]])]): String =
    val day = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm")
    def when(i: Option[Instant]) = i.fold("-")(_.atZone(prague).format(day))
    val rows = stored.map {
      case (z, Left(err)) => f"  ${z.code}%-6s ERROR $err"
      case (z, Right(slots)) =>
        val c = Store.coverage(slots)
        f"  ${z.code}%-6s ${c.rows}%7d  ${when(c.first)}  ${when(c.last)}  ${c.missingSlots}%7d  ${c.incompleteRows}%10d"
    }
    val head = f"  ${"Zone"}%-6s ${"Rows"}%7s  ${"First (Prague)"}%-16s  ${"Last (Prague)"}%-16s  ${"Gaps"}%7s  ${"Incomplete"}%10s"
    (s"Stored history:" :: head :: rows).mkString("\n") +
      "\n  Gaps = missing 15-min slots. Incomplete = rows with an empty value" +
      "\n  (normal for the rest of today: prices are known, generation is not yet)."

  def modelIntro(trainDays: Int, testDays: Int): String =
    s"""Fundamental model: price explained by residual load (demand minus wind and solar).
       |Backtest: each of the last $testDays days is explained by a curve fitted only on the
       |$trainDays days before it. The model is given the actual residual load, so this shows how
       |much of the price fundamentals explain, not yet a forecast.
       |""".stripMargin

  def model(zone: Zone, result: Option[ZoneModel]): String =
    val title = s"== ${zone.label} (${zone.code}) =="
    result match
      case None => s"$title\n  not enough history (run collect for at least ~3 months)"
      case Some(m) =>
        val best = m.scores.toMap.apply(m.driver)
        def row(label: String, error: Double, note: String = "") = f"    $label%-46s $error%6.1f$note"
        val errors =
          m.scores.map((d, sc) => row(s"model: ${d.label}", sc.model, if d == m.driver then "  ← used" else "")) ++
            List(row("naive: same slot yesterday", best.yesterday), row("naive: same slot last week", best.lastWeek))
        val curve = m.curve.fold("    n/a") { c =>
          val picks = List(0, 5, 10, 15, c.knots.size - 1).distinct.map(c.knots)
          "    " + picks.map((mw, p) => f"${mw / 1000}%.1f GW → $p%.0f €").mkString("  |  ")
        }
        val check =
          if m.hours.isEmpty then "  no complete day to check"
          else
            val actual = m.hours.map(_.actual).sum / m.hours.size
            val fundamental = m.hours.map(_.fundamental).sum / m.hours.size
            val hi = m.hours.maxBy(_.gap)
            val lo = m.hours.minBy(_.gap)
            f"""  ${m.checkedDay} (last complete day): actual avg $actual%.2f €, fundamentals say $fundamental%.2f € (${actual - fundamental}%+.2f)
               |    most above fundamentals: ${hi.hour}%02d:00 (${hi.gap}%+.1f €)   most below: ${lo.hour}%02d:00 (${lo.gap}%+.1f €)""".stripMargin
        f"""$title
           |  Price driver: ${m.driver.label}
           |  Average error, EUR/MWh (lower is better):
           |${errors.mkString("\n")}
           |  Merit-order curve now (residual load → typical price):
           |$curve
           |$check""".stripMargin

  // ---- Daily pipeline report ----

  private def priceLine(label: String, prices: List[PricePoint]): String =
    val avg = Analysis.average(prices)
    val lo = prices.minBy(_.eurPerMwh)
    val hi = prices.maxBy(_.eurPerMwh)
    f"  $label%-13s avg $avg%8.2f €   low ${clock(lo.time)} (${lo.eurPerMwh}%.2f)   high ${clock(hi.time)} (${hi.eurPerMwh}%.2f)"

  // Merge blocks of the same action that only have idle time between them, so a plan
  // reads "charge 01:00-04:15" instead of five 15-minute pieces. "*" = not every slot in it.
  def phases(blocks: List[Block]): List[(Action, Instant, Instant, Boolean)] =
    blocks.foldLeft(List.empty[(Action, Instant, Instant, Boolean)]) {
      case ((a, start, end, gaps) :: rest, b) if a == b.action => (a, start, b.end, gaps || end != b.start) :: rest
      case (acc, b) => (b.action, b.start, b.end, false) :: acc
    }.reverse

  private def planLine(blocks: List[Block]): String =
    if blocks.isEmpty then "stay idle"
    else
      phases(blocks).map { (a, start, end, gaps) =>
        s"${if a == Action.Charge then "charge" else "sell"} ${clock(start)}-${clock(end)}${if gaps then "*" else ""}"
      }.mkString(", ")

  def outlook(o: Outlook, battery: Battery): String =
    val forecasts = o.forecasts.map {
      case (m, Right(ps)) => priceLine(m.label, ps)
      case (m, Left(why)) => f"  $m%-13s n/a: $why"
    }
    val shadow = o.shadow.map {
      case (m, Right(ps)) => priceLine(m.label, ps) + "   (shadow: logged and scored, not traded)"
      case (m, Left(why)) => f"  $m%-13s n/a: $why"
    }
    val real = o.actual.fold("  real prices   not published yet")(ps => priceLine("real prices", ps) + "   (published)")
    val ranking =
      if o.ranking.isEmpty then Nil
      else List("  Recent track (backtest, battery capture): " + o.ranking.map((m, c) => f"$m ${c * 100}%.0f%%").mkString(", ")) ++
        o.followed.map(c => s"  The battery follows ${c.method}: ${c.reason}").toList
    val plan = o.best.flatMap((m, ps) => BatteryOptimizer.optimize(ps, battery).map(m -> _)).fold("  Battery: no forecast to plan on") { (m, p) =>
      f"  Battery plan on the $m forecast: ${planLine(p.blocks)} -> expected ${p.profitEur}%.2f €"
    }
    (s"== ${o.zone.label} (${o.zone.code}) ==" :: forecasts ++ shadow ++ (real :: ranking) ++ (plan :: atRealPrices(o.scores))).mkString("\n")

  // Each method's plan replayed at the real prices, all on one line:
  // "naive 153 € 42% err 156" = earned, share of the perfect-foresight profit, avg price error
  private def atRealPrices(scores: List[DayScore]): List[String] =
    scores.headOption.toList.map { first =>
      val parts = scores.map { sc =>
        val pct = if sc.possible > 0 then f" ${sc.earned / sc.possible * 100}%.0f%%" else ""
        f"${sc.method} ${sc.earned}%.0f €$pct err ${sc.avgError}%.0f"
      }
      f"  At real prices (${first.possible}%.0f € possible): " + parts.mkString(", ")
    }

  def scoreTable(title: String, summaries: List[ScoreSummary]): String =
    if summaries.isEmpty then s"$title\n  nothing to score yet"
    else
      val head = f"  ${"Zone"}%-6s ${"Method"}%-30s ${"Days"}%5s ${"Avg error"}%10s ${"Battery earned / possible"}%27s ${"Capture"}%8s"
      val rows = summaries.map { s =>
        val capture = s.capture.fold("-")(c => f"${c * 100}%.0f%%")
        f"  ${s.zone.code}%-6s ${s.method}%-30s ${s.days}%5d ${s.avgError}%10.1f ${s.earned}%12.0f € / ${s.possible}%9.0f € ${capture}%8s"
      }
      (title :: head :: rows).mkString("\n") +
        "\n  Avg error in €/MWh. Capture = share of the perfect-foresight battery profit the forecast actually earned."

  def backtest(days: Int, trainDays: Int, result: Pipeline.BacktestResult): String =
    val intro =
      s"""Backtest: the last $days days replayed through FORECAST -> BATTERY PLAN -> REAL PRICES.
         |Curves and weather models are trained only on the $trainDays days before each day they predict.
         |  naive          yesterday's prices
         |  weather        merit-order curve x residual load predicted from the weather forecast issued the day before
         |  ${Lear.Name}           LASSO regression per quarter-hour on past prices + the weather-based fundamentals (the research benchmark)
         |  ${Combine.Mix}            weighted average of naive, weather and lear (weights from each one's error over the previous ${Combine.Window} days)
         |  ${ProfitMix.Name}     the same blend, weights chosen for battery profit over the previous ${Combine.Window} days (research)
         |  ${ShapeMix.Name}      the same as mix, but weights from the error on the day's shape, not its level (research)
         |  ${Pipeline.PerfectWeather}  the same curve x the REAL residual load: the ceiling, as if the weather forecast were perfect
         |""".stripMargin
    List(intro, weatherAccuracy(result.weather), scoreTable("Results:", TrackRecord.summarize(result.scores)), risk(Risk.of(result.scores)),
      "\n" + Significance.report(Significance.all(result.scores)), "\n" + rules(Pipeline.judgeRules(result.scores)))
      .mkString("\n")

  // The two ways of choosing the method, replayed day by day on the same days
  def rules(results: List[Pipeline.RuleResult]): String =
    val (a, b) = (Pipeline.Rules(0)._1, Pipeline.Rules(1)._1)
    val rows = Pipeline.zones.flatMap { z =>
      for
        ra <- results.find(r => r.zone == z && r.rule == a)
        rb <- results.find(r => r.zone == z && r.rule == b)
      yield
        val days = ra.earned.keySet.intersect(rb.earned.keySet).toList.sortBy(_.toEpochDay)
        val (ea, eb) = (days.map(ra.earned).sum, days.map(rb.earned).sum)
        val test = Significance.dieboldMariano(days.map(d => rb.earned(d) - ra.earned(d)))
          .fold("no difference to test")((_, p) => f"p $p%.3f" + (if p < Significance.Level then " (real)" else " (could be luck)"))
        f"  ${z.code}%-6s ${days.size}%5d ${f"$ea%.0f €"}%24s ${f"$eb%.0f €"}%28s ${f"${(eb - ea) / math.max(days.size, 1)}%+.1f €/day"}%14s  $test"
    }
    val head = f"  ${"Zone"}%-6s ${"Days"}%5s ${a}%24s ${b}%28s ${"Difference"}%14s"
    (s"Which method should the battery follow? Each rule replayed day by day, seeing only the ${Pipeline.RankDays} days before:" :: head :: rows).mkString("\n")

  def weatherAccuracy(acc: List[Pipeline.WeatherAccuracy]): String =
    if acc.isEmpty then "Weather model: no weather history (run collect)\n"
    else
      val head = f"  ${"Zone"}%-6s ${"Hours"}%6s ${"Avg load"}%9s ${"Load err"}%9s ${"Solar err"}%10s ${"Wind err"}%9s ${"Residual err"}%13s"
      val rows = acc.map(a =>
        f"  ${a.zone.code}%-6s ${a.hours}%6d ${a.avgLoad}%9.0f ${a.load}%9.0f ${a.solar}%10.0f ${a.wind}%9.0f ${a.residual}%13.0f   (${a.residual / a.avgLoad * 100}%.1f%% of load)"
      )
      ("Weather model: forecast MW vs real MW, average error per hour" :: head :: rows).mkString("\n") + "\n"

  def risk(stats: List[RiskStats]): String =
    if stats.isEmpty then ""
    else
      val head = f"  ${"Zone"}%-6s ${"Method"}%-30s ${"€/year"}%9s ${"Volatility/yr"}%14s ${"Sharpe"}%7s ${"Max drawdown"}%13s ${"Losing days"}%12s ${"Worst day"}%10s"
      val rows = stats.map { r =>
        f"  ${r.zone.code}%-6s ${r.method}%-30s ${r.perYearEur}%9.0f ${r.volatilityPerYear}%14.0f ${r.sharpe.fold("-")(x => f"$x%.1f")}%7s ${r.maxDrawdownEur}%13.0f ${r.losingDays}%5d of ${r.days}%-4d ${r.worstDayEur}%10.0f"
      }
      ("\nRisk of the battery's daily profit (1 MWh / 0.5 MW):" :: head :: rows).mkString("\n") +
        "\n  €/year = average day x 365. Sharpe = €/year ÷ volatility/yr (higher = steadier). Max drawdown = worst fall of cumulative profit from its peak."

  def ingestNotes(weather: List[(Zone, String)], market: String): String =
    "Inputs: weather " + weather.map((z, w) => s"${z.code} $w").mkString(", ") + s"; market signals: $market"

  def market(signals: Either[String, Signals]): String = signals match
    case Left(err) => s"Market signals: $err"
    case Right(sig) =>
      val gas = sig.gas.lastOption.fold("  EU gas: no data yet") { last =>
        val yearAgo = sig.gas.find(_.month == last.month.minusYears(1))
        val change = yearAgo.fold("")(y => f", 12 months earlier ${y.usdPerMmbtu}%.2f (${(last.usdPerMmbtu / y.usdPerMmbtu - 1) * 100}%+.0f%%)")
        f"  EU gas (IMF via FRED, monthly, USD/MMBtu): ${last.usdPerMmbtu}%.2f in ${last.month}$change"
      }
      val wanted = List("Solar AC", "Wind onshore", "Wind offshore", "Battery storage (power)")
      val cap = sig.capacityDE.map(_.month).maxOption.fold("  Germany installed capacity: no data yet") { latest =>
        val parts = wanted.flatMap { src =>
          for
            now <- sig.capacityDE.find(c => c.month == latest && c.source == src)
            ago = sig.capacityDE.find(c => c.month == latest.minusYears(1) && c.source == src)
          yield f"$src ${now.gw}%.1f" + ago.fold("")(a => f" (${now.gw - a.gw}%+.1f)")
        }
        s"  Germany installed capacity, GW in $latest (change over 12 months): " + parts.mkString(", ")
      }
      s"Market signals (context only, not used by the forecasts yet):\n$gas\n$cap"

  def daily(
      now: Instant,
      ingest: List[(Zone, Either[String, Int])],
      published: List[(Zone, String)],
      outlooks: List[Outlook],
      logged: Either[String, Boolean],
      track: List[ScoreSummary],
      logError: Option[String],
      battery: Battery
  ): String =
    val stamp = now.atZone(prague).format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm"))
    val data = ingest.zip(published).map { case ((z, r), (_, pub)) =>
      val hist = r.fold(e => s"history ERROR $e", n => s"history updated ($n slots)")
      f"  ${z.code}%-6s $hist; tomorrow's prices: $pub"
    }
    val day = outlooks.headOption.fold("")(_.day.toString)
    val log = logged match
      case Right(true)  => "Tomorrow's forecasts were logged (made before the 12:00 auction deadline, so they count)."
      case Right(false) => "Tomorrow's forecasts were NOT logged: it's past 12:00, too late to trade. Run before noon to build the track record."
      case Left(err)    => s"Could not log forecasts: $err"
    List(
      s"=== EU power: daily run $stamp (Prague) ===",
      "Data:\n" + data.mkString("\n"),
      s"Tomorrow, $day:\n" + outlooks.map(outlook(_, battery)).mkString("\n\n") +
        "\n\n  * = in parts, with short pauses inside the window. err = avg price error, €/MWh.",
      log,
      logError.fold(scoreTable("Track record (logged forecasts scored against real prices):", track))(e => s"Track record unreadable: $e")
    ).mkString("\n\n")

  def bar(price: Double, maxPrice: Double): String =
    val blocks = math.max(0, (price / maxPrice * 30).toInt)
    "█" * blocks

  def chart(plan: BatteryPlan): String =
    val byHour = plan.schedule.groupBy((point, _) => point.time.atZone(prague).getHour)
    
    val hours = byHour.toList.sortBy(_._1).map { (hour, slots) =>
      (hour, Analysis.average(slots.map(_._1)), slots.map(_._2))
    }

    val maxPrice = hours.map(_._2).max

    hours.map { (hour, price, actions) =>
      val label =
        if actions.contains(Action.Charge) then "⬇ charge"
        else if actions.contains(Action.Discharge) then "⬆ sell"
        else ""
      f"  $hour%02d:00 $price%8.2f € ${bar(price, maxPrice)}%-30s $label"
    }.mkString("\n")
