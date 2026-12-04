//> using scala 3
//> using dep com.softwaremill.sttp.client4::core:latest.release
//> using dep com.lihaoyi::upickle:latest.release

import sttp.client4.quick.*
import upickle.default.*
import java.time.{Instant, ZoneId}

// The raw shape of the API's JSON (we only keep the fields we need)
case class ApiResponse(unix_seconds: List[Long], price: List[Double]) derives ReadWriter

// One price at one moment in time
case class PricePoint(time: Instant, eurPerMwh: Double)

// Summary of one day
case class Stats(avg: Double, min: PricePoint, max: PricePoint, negativeCount: Int)

// Download prices for one bidding zone and turn them into PricePoints
def fetch(zone: String): List[PricePoint] =
  val body = quickRequest
    .get(uri"https://api.energy-charts.info/price?bzn=$zone")
    .send()
    .body
  val api = read[ApiResponse](body)
  api.unix_seconds
    .zip(api.price)
    .map((t, p) => PricePoint(Instant.ofEpochSecond(t), p))

// Calculate stats - foldLeft walks the list once, carrying (sum, count)
def stats(points: List[PricePoint]): Stats =
  val (sum, count) = points.foldLeft((0.0, 0)) { case ((s, c), p) =>
    (s + p.eurPerMwh, c + 1)
  }
  Stats(
    avg = sum / count,
    min = points.minBy(_.eurPerMwh),
    max = points.maxBy(_.eurPerMwh),
    negativeCount = points.count(_.eurPerMwh < 0)
  )

@main def run(): Unit =
  val points = fetch("CZ")
  val s = stats(points)
  val prague = ZoneId.of("Europe/Prague")
  def show(p: PricePoint) =
    f"${p.eurPerMwh}%.2f EUR/MWh at ${p.time.atZone(prague).toLocalTime}"

  println(s"CZ day-ahead prices (${points.size} intervals)")
  println(f"Average:  ${s.avg}%.2f EUR/MWh")
  println(s"Cheapest: ${show(s.min)}")
  println(s"Highest:  ${show(s.max)}")
  println(s"Negative-price intervals: ${s.negativeCount}")
