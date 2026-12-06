package power

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.Path
import java.time.{Instant, LocalDate}
import java.time.format.DateTimeFormatter
import java.util.Locale

// DASHBOARD: everything the system knows, as one HTML page with charts.
// reports/dashboard.html is rewritten by every daily run (and by `scala run . -- dashboard`).
// It is a single file: open it with a double-click, no server, no internet needed.
//
//   Tomorrow      each method's price forecast, the real prices once published,
//                 and the battery plan (when to charge, when to sell)
//   Track record  backtest: cumulative battery profit per method vs perfect foresight,
//                 share of the possible profit captured, and the risk numbers
//   Merit order   every hour of the training window: residual load -> price, and the fitted curve
object Dashboard:
  import Charts.*
  import Fundamentals.Market

  final case class Merit(driver: Driver, curve: Curve, samples: Vector[Sample], trainDays: Int)

  final case class Panel(
      zone: Zone,
      outlook: Outlook,
      plan: Option[(Method, BatteryPlan)], // the method the battery follows, and its plan
      scores: List[DayScore],              // backtest days for this zone
      merit: Option[Merit]
  )

  final case class Data(generated: Instant, day: LocalDate, panels: List[Panel])

  // Pure: collect what the page shows
  def build(
      now: Instant,
      outlooks: List[Outlook],
      scores: List[DayScore],
      history: Map[Zone, List[Slot]],
      today: LocalDate,
      s: Settings
  ): Data =
    val panels = outlooks.map { o =>
      val plan = o.best.flatMap((m, ps) => BatteryOptimizer.optimize(ps, s.battery).map(m -> _))
      val merit = ZoneModel.analyse(o.zone, history, today, s.trainDays, s.testDays).flatMap { zm =>
        zm.curve.map { c =>
          val from = today.minusDays(s.trainDays)
          // One point per hour is plenty to see the shape (and keeps the page light)
          val hourly = Fundamentals.samples(o.zone, zm.driver, history).filter { x =>
            val d = Fundamentals.day(x.time)
            !d.isBefore(from) && d.isBefore(today) && x.time.getEpochSecond % 3600 == 0
          }
          Merit(zm.driver, c, hourly, s.trainDays)
        }
      }
      Panel(o.zone, o, plan, scores.filter(_.zone == o.zone), merit)
    }
    Data(now, outlooks.headOption.fold(today.plusDays(1))(_.day), panels)

  // ---- how each method looks, everywhere on the page ----

  // Colour follows the method (fixed slots), never its rank
  def slot(method: Method): Int = method match
    case Forecast.Naive          => 1
    case Forecast.FromWeather    => 2
    case Forecast.Official       => 3
    case Pipeline.PerfectWeather => 4
    case Combine.Mix             => 5
    case Lear.Name               => 6
    case _                       => 0 // real prices / perfect foresight: primary ink

  def short(method: Method): String = method match
    case Pipeline.PerfectWeather => "perfect weather"
    case other                   => other.label

  def describe(method: Method): String = method match
    case Forecast.Naive          => "naive: yesterday's prices again"
    case Forecast.FromWeather    => "weather: merit-order curve x residual load from our weather model"
    case Forecast.Official       => "official: merit-order curve x the grid operators' forecasts"
    case Combine.Mix             => "mix: weighted average of naive, weather and lear (the more accurate lately, the more weight)"
    case Lear.Name               => "lear: LASSO regression per quarter-hour on past prices and weather-based fundamentals (the research benchmark)"
    case Pipeline.PerfectWeather => "perfect weather: the curve with the real residual load (the ceiling of this model)"
    case other                   => other.label

  private val clock = DateTimeFormatter.ofPattern("HH:mm")
  private val shortDay = DateTimeFormatter.ofPattern("MMM d", Locale.ENGLISH)
  private val longDay = DateTimeFormatter.ofPattern("EEEE d MMMM yyyy", Locale.ENGLISH)
  private def hhmm(t: Instant) = t.atZone(Market).format(clock)
  private def money(d: Double) = (if d < 0 then "−" else "") + String.format(Locale.ROOT, "%,.0f €", math.abs(d))
  private def pct(d: Double) = String.format(Locale.ROOT, "%.0f%%", d * 100)

  private def legend(items: List[(String, String)]): String =
    items.map((c, name) => s"""<span><i style="background:$c"></i>${esc(name)}</span>""").mkString("""<div class="legend">""", "", "</div>")

  // ---- Tomorrow ----

  def forecastCard(p: Panel): String =
    val o = p.outlook
    val slots = Forecast.slotsOf(o.day).toVector
    def align(ps: List[PricePoint]) = { val m = ps.map(x => x.time -> x.eurPerMwh).toMap; slots.map(m.get) }
    val series = o.forecasts.collect { case (m, Right(ps)) => Series(short(m), slot(m), align(ps)) } ++
      o.actual.map(ps => Series("real", 0, align(ps)))
    def index(t: Instant) = { val i = slots.indexOf(t); if i < 0 then slots.size else i }
    val bands = p.plan.toList.flatMap((_, plan) => plan.blocks.collect {
      case Block(Action.Charge, a, b)    => Band(index(a), index(b), sell = false)
      case Block(Action.Discharge, a, b) => Band(index(a), index(b), sell = true)
    })
    val ticks = slots.indices.filter(i => slots(i).atZone(Market).getMinute == 0 && slots(i).atZone(Market).getHour % 3 == 0).toVector
    val chart = Charts.line(LineChart(s"fc-${p.zone.code}", slots.map(hhmm), ticks, series, "€/MWh", bands))
    val missing = o.forecasts.collect { case (m, Left(why)) => s"<li><b>${esc(m.label)}</b> not available: ${esc(why)}</li>" }
    val realNote = if o.actual.isEmpty then List("<li><b>real</b> prices: not published yet (the auction result comes out around 13:00)</li>") else Nil
    val planNote = p.plan.fold("<p class=\"note\">No battery plan: no forecast available.</p>") { (m, plan) =>
      val why = o.followed.filter(_.method == m).fold("best recent track record")(_.reason)
      s"""<p class="note">The battery follows <b>${esc(short(m))}</b> (${esc(why)}): expected <b>${money(plan.profitEur)}</b> for the day.</p>"""
    }
    val keys = series.map(s => color(s.slot) -> s.name) ++
      Option.when(bands.nonEmpty)(List("var(--charge)" -> "charge", "var(--ink)" -> "sell")).toList.flatten
    s"""<section class="card">
       |<h3>${esc(p.zone.label)} <small>${esc(p.zone.code)}</small></h3>
       |${legend(keys)}
       |$chart
       |$planNote
       |<ul class="note">${(missing ++ realNote).mkString}</ul>
       |</section>""".stripMargin

  // ---- Track record ----

  def backtestCard(p: Panel): String =
    if p.scores.isEmpty then s"""<section class="card"><h3>${esc(p.zone.label)}</h3><p class="note">No backtest days yet.</p></section>"""
    else
      val days = p.scores.map(_.day).distinct.sortBy(_.toEpochDay).toVector
      val shown = List(Forecast.Naive, Forecast.FromWeather, Lear.Name, Combine.Mix, Forecast.Official, Pipeline.PerfectWeather)
      val methods = shown.filter(m => p.scores.exists(_.method == m))
      def cumulative(byDay: Map[LocalDate, Double]): Vector[Option[Double]] =
        days.scanLeft((0.0, Option.empty[Double])) { case ((acc, _), d) =>
          byDay.get(d).fold((acc, None))(v => (acc + v, Some(acc + v)))
        }.tail.map(_._2)
      val possible = p.scores.groupBy(_.day).view.mapValues(_.head.possible).toMap
      def earnedByDay(m: Method) = p.scores.filter(_.method == m).map(s => s.day -> s.earned).toMap
      val series = methods.map(m => Series(short(m), slot(m), cumulative(earnedByDay(m)))) :+
        Series("perfect foresight", 0, cumulative(possible))
      // A label every week, counted back from the last day so the newest date is always shown
      val ticks = days.indices.reverse.filter(i => (days.size - 1 - i) % 7 == 0).reverse.toVector
      val chart = Charts.line(LineChart(s"bt-${p.zone.code}", days.map(_.format(shortDay)), ticks, series, "€ total"))

      val summary = TrackRecord.summarize(p.scores).sortBy(s => -s.capture.getOrElse(0.0))
      val bars = summary.map { s =>
        val c = s.capture.getOrElse(0.0)
        val tip = s"${short(s.method)}: kept ${pct(c)} of the perfect-foresight profit (${money(s.earned)} of ${money(s.possible)} over ${s.days} days)"
        s"""<div class="bar" data-tip="${esc(tip)}"><span class="name">${esc(short(s.method))}</span>""" +
          s"""<span class="track"><span style="width:${num(math.max(0, math.min(1, c)) * 100)}%;background:${color(slot(s.method))}"></span></span>""" +
          s"""<span class="val">${pct(c)}</span></div>"""
      }.mkString

      val risk = Risk.of(p.scores).sortBy(r => slot(r.method)).map { r =>
        s"<tr><td>${esc(short(r.method))}</td><td>${money(r.totalEur)}</td><td>${money(r.perYearEur)}</td>" +
          s"<td>${r.sharpe.fold("–")(num)}</td><td>${money(r.maxDrawdownEur)}</td><td>${r.losingDays} / ${r.days}</td><td>${money(r.worstDayEur)}</td></tr>"
      }.mkString
      s"""<section class="card">
         |<h3>${esc(p.zone.label)} <small>${esc(p.zone.code)} · ${days.size} days, ${days.head.format(shortDay)} – ${days.last.format(shortDay)}</small></h3>
         |${legend(series.map(s => color(s.slot) -> s.name))}
         |$chart
         |<h4>Share of the possible profit kept</h4>
         |<div class="bars">$bars</div>
         |${edgeTable(p)}
         |<h4>Risk</h4>
         |<div class="scroll"><table><thead><tr><th>method</th><th>total</th><th>per year</th><th>Sharpe</th><th>max drawdown</th><th>losing days</th><th>worst day</th></tr></thead><tbody>$risk</tbody></table></div>
         |</section>""".stripMargin

  // Is one method's lead real or luck? (Diebold-Mariano test, see Significance.scala)
  def edgeTable(p: Panel): String =
    val cs = Significance.all(p.scores).filter(_.zone == p.zone)
    if cs.isEmpty then "" else
      val rows = cs.map { c =>
        val unit = if c.measure == Measure.Profit then "€/day" else "€/MWh"
        val edge = (if c.meanEdge < 0 then "−" else "+") + num(math.abs(c.meanEdge)) + " " + unit
        val mark = if c.significant then "✓ real" else "could be luck"
        s"<tr><td>${esc(c.better.label)} vs ${esc(c.than.label)}</td><td>${esc(if c.measure == Measure.Profit then "battery profit" else "price error")}</td>" +
          s"<td>$edge</td><td>${String.format(Locale.ROOT, "%.3f", c.pValue)}</td><td>${esc(if c.significant && c.meanEdge < 0 then s"✓ real: ${c.than} better" else mark)}</td></tr>"
      }.mkString
      s"""<h4>Is the edge real?</h4>
         |<p class="note">Diebold-Mariano test on the daily results. Edge &gt; 0 = the first method did better. p below 0.05 = real, not luck.</p>
         |<div class="scroll"><table><thead><tr><th>comparison</th><th>measure</th><th>edge per day</th><th>p-value</th><th>verdict</th></tr></thead><tbody>$rows</tbody></table></div>""".stripMargin

  // ---- Merit order ----

  def meritCard(p: Panel): String =
    p.merit.fold(s"""<section class="card"><h3>${esc(p.zone.label)}</h3><p class="note">Not enough history for a curve.</p></section>""") { m =>
      val fmt = DateTimeFormatter.ofPattern("MMM d HH:mm", Locale.ENGLISH)
      val chart = Charts.scatter(Scatter(
        s"mo-${p.zone.code}",
        m.samples.map(x => (x.driverMw / 1000, x.price, x.time.atZone(Market).format(fmt))),
        m.curve.knots.map((mw, price) => (mw / 1000, price)),
        m.driver.label, "GW", "€/MWh"
      ))
      s"""<section class="card">
         |<h3>${esc(p.zone.label)} <small>${esc(p.zone.code)}</small></h3>
         |${legend(List(color(1) -> s"each hour, last ${m.trainDays} days", color(0) -> "fitted curve (median per load level)"))}
         |$chart
         |</section>""".stripMargin
    }

  // ---- Headline tiles ----

  def tile(p: Panel): String =
    val captureOf = p.outlook.ranking.toMap
    val body = p.plan.fold("""<div class="hero">–</div><div class="sub">no forecast</div>""") { (m, plan) =>
      val track = captureOf.get(m).fold("")(c => s" · kept ${pct(c)} recently")
      s"""<div class="hero">${money(plan.profitEur)}</div><div class="sub">expected battery profit tomorrow, on <b>${esc(short(m))}</b>$track</div>"""
    }
    val avg = p.plan.map(_._2.schedule.map(_._1.eurPerMwh)).filter(_.nonEmpty).fold("")(ps =>
      s"""<div class="sub">forecast average ${num(ps.sum / ps.size)} €/MWh</div>""")
    s"""<div class="tile"><div class="label">${esc(p.zone.label)}</div>$body$avg</div>"""

  // ---- The page ----

  def html(d: Data): String =
    val generated = d.generated.atZone(Market).format(DateTimeFormatter.ofPattern("d MMM yyyy, HH:mm", Locale.ENGLISH))
    val methods = List(Forecast.Naive, Forecast.FromWeather, Combine.Mix, Forecast.Official, Pipeline.PerfectWeather)
      .map(m => s"""<li><i style="background:${color(slot(m))}"></i>${esc(describe(m))}</li>""").mkString
    s"""<!DOCTYPE html>
       |<html lang="en">
       |<head>
       |<meta charset="utf-8">
       |<meta name="viewport" content="width=device-width, initial-scale=1">
       |<title>Power dashboard · ${d.day}</title>
       |<style>$css</style>
       |</head>
       |<body>
       |<main>
       |<header>
       |<h1>Power prices &amp; battery · ${d.day.format(longDay)}</h1>
       |<p class="note">Made $generated (Prague time) from the saved history, weather and forecasts. Hover a chart for values; every chart has a table view.</p>
       |</header>
       |<div class="tiles">${d.panels.map(tile).mkString}</div>
       |
       |<h2>Tomorrow</h2>
       |<p class="lead">Each method's price forecast for every 15 minutes. The strip underneath is the battery plan (1 MWh, 0.5 MW): charge when cheap, sell when expensive.</p>
       |<ul class="methods">$methods</ul>
       |<div class="grid">${d.panels.map(forecastCard).mkString}</div>
       |
       |<h2>Track record</h2>
       |<p class="lead">Backtest: every past day replayed as if it were tomorrow. Each method's battery plan is paid at the real prices and added up. The black line is the most any plan could have earned (perfect foresight); the gap is the cost of forecast errors.</p>
       |<div class="grid">${d.panels.map(backtestCard).mkString}</div>
       |
       |<h2>Merit order</h2>
       |<p class="lead">Why prices move: when little wind and sun leave a lot of demand for coal and gas plants (high residual load), the price climbs the curve. This curve, fitted on the recent days, turns a residual-load forecast into a price forecast.</p>
       |<div class="grid">${d.panels.map(meritCard).mkString}</div>
       |</main>
       |<div id="tip" hidden></div>
       |<script>$js</script>
       |</body>
       |</html>
       |""".stripMargin

  def write(dir: Path, page: String): IO[Path] =
    IO.blocking {
      val file = dir.resolve("dashboard.html")
      SafeFile.writeAtomic(file, page)
      file
    }

  // Dashboard from saved data only (no downloads): tomorrow's weather forecast must already be saved
  def offline(s: Settings, today: LocalDate, now: Instant): IO[Either[String, Path]] =
    val zones = Pipeline.zones
    for
      loaded  <- zones.traverse(z => s.store.load(z).map(z -> _))
      weather <- zones.traverse(z => s.weatherStore.load(z).map(z -> _))
      result <- loaded.collect { case (z, Left(e)) => s"${z.code}: $e" } match
        case errors if errors.nonEmpty => IO.pure(Left(errors.mkString("\n")))
        case _ =>
          // Minutes of number crunching (the 30-day backtest): on a blocking thread
          IO.blocking {
            val history = loaded.collect { case (z, Right(x)) => z -> x }.toMap
            val rows = weather.collect { case (z, Right(r)) => z -> r }.toMap
            val tomorrow = today.plusDays(1)
            val hourly: Map[Zone, Either[String, Map[Instant, Components]]] =
              zones.map(z => z -> WeatherModel(z, history(z), rows.getOrElse(z, Nil)).predict(tomorrow, s.trainDays)).toMap
            val fromWeather: Map[Zone, Either[String, Map[Instant, Double]]] =
              hourly.map((z, h) => z -> h.map(WeatherModel.residualBySlot(tomorrow, _)))
            val lear = Pipeline.learForecasts(history, hourly, tomorrow)
            val official: Map[Zone, Either[String, Map[Instant, Double]]] =
              zones.map(z => z -> Left("not downloaded (the dashboard command works offline; the daily run fetches it)")).toMap
            val bt = Pipeline.backtest(history, rows, today, s.copy(testDays = Pipeline.RankDays))
            val ranking = Pipeline.rank(bt.scores)
            val outlooks = zones.map { z =>
              val weights = Combine.weights(bt.scores, z, tomorrow)
              Pipeline.outlook(z, tomorrow, today, history, official, fromWeather, s, weights, lear(z))
                .copy(ranking = ranking.getOrElse(z, Nil), followed = Pipeline.choose(bt.scores, z))
            }
            html(build(now, outlooks, bt.scores, history, today, s))
          }.flatMap(page => write(s.reportsDir, page).map(Right(_)))
    yield result

  // Colours: the validated reference palette, its own steps in dark mode (not an automatic flip)
  val css: String = Asset.text("dashboard.css")

  // Hover: crosshair + values on line charts, nearest hour on the merit-order cloud, text on bars
  val js: String = Asset.text("dashboard.js")
