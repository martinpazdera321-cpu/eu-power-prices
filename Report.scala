package power

import java.time.{Instant, ZoneId}
import java.time.format.DateTimeFormatter

// Turns results into text for the terminal
object Report:
  private val prague = ZoneId.of("Europe/Prague")
  private val hhmm = DateTimeFormatter.ofPattern("HH:mm")
  private def clock(i: Instant): String = i.atZone(prague).format(hhmm)

  def zone(zone: Zone, result: Either[FetchError, Stats]): String = result match
    case Left(err) => s"== ${zone.label} (${zone.code}) ==\n  ERROR: ${err.message}"
    case Right(s) =>
      val window = s.cheapestWindow.fold("n/a") { w =>
        f"${clock(w.start)}-${clock(w.end)} (avg ${w.avgPrice}%.2f EUR/MWh)"
      }
      f"""== ${zone.label} (${zone.code}) ==
         |  Average:              ${s.avg}%.2f EUR/MWh
         |  Cheapest slot:        ${s.min.eurPerMwh}%.2f EUR/MWh at ${clock(s.min.time)}
         |  Highest slot:         ${s.max.eurPerMwh}%.2f EUR/MWh at ${clock(s.max.time)}
         |  Negative-price slots: ${s.negativeCount}
         |  Cheapest 3h window:   $window""".stripMargin

  // Price spread between the most expensive and cheapest zone (by average)
  def spread(avgs: List[(Zone, Double)]): String =
    if avgs.size < 2 then "Spread: not enough zones with data"
    else
      val (hiZone, hi) = avgs.maxBy(_._2)
      val (loZone, lo) = avgs.minBy(_._2)
      f"Spread: ${hi - lo}%.2f EUR/MWh (most expensive ${hiZone.code}, cheapest ${loZone.code})"
