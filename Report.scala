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
