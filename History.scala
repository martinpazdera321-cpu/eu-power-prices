package power

import cats.effect.IO
import cats.syntax.all.*
import sttp.client4.quick.*

import java.time.{Instant, LocalDate}
import scala.collection.immutable.TreeMap
import scala.concurrent.duration.*
import scala.util.Try

// Downloads history: day-ahead prices + load, residual load, solar and wind,
// joined into one row per 15-minute slot.
object History:

  // Names of the series we keep, as the Energy-Charts API calls them
  val Load = "Load"
  val ResidualLoad = "Residual load"
  val Solar = "Solar"
  val WindOnshore = "Wind onshore"
  val WindOffshore = "Wind offshore"

  // Generation and load as parsed from the API: one list of values per series,
  // aligned with `times`
  final case class Power(times: List[Instant], series: Map[String, List[Option[Double]]]):
    def value(name: String, index: Int): Option[Double] =
      series.get(name) match
        case None         => Some(0.0) // the country has no such source at all (e.g. offshore wind in Czechia)
        case Some(values) => values(index) // null in the data = really missing

  // The API answers HTTP 429 (too many requests) when hit too fast, and says nothing
  // about its limit. So history requests go one at a time with a short pause, and
  // are retried patiently: after 2s, 4s, 8s and 16s.
  val pause: FiniteDuration = 1.second

  def politely[A](request: IO[Either[FetchError, A]]): IO[Either[FetchError, A]] =
    IO.sleep(pause) >> Api.withRetry(request, attemptsLeft = 5, delay = 2.seconds)

  // Fetch one zone for a date range (both days included, local market time)
  def fetchRange(zone: Zone, from: LocalDate, to: LocalDate): IO[Either[FetchError, List[Slot]]] =
    val (start, end) = (from.toString, to.toString)
    for
      prices <- politely(
        Api.get(zone, uri"https://api.energy-charts.info/price?bzn=${zone.code}&start=$start&end=$end")
          .map(_.flatMap(parsePrices(zone, _)))
      )
      power <- politely(
        Api.get(zone, uri"https://api.energy-charts.info/public_power?country=${zone.country}&start=$start&end=$end")
          .map(_.flatMap(parsePower(zone, _)))
      )
    yield (prices, power).mapN(join)

  // Split a long range into calendar months, so each request stays a sensible size
  def months(from: LocalDate, to: LocalDate): List[(LocalDate, LocalDate)] =
    Iterator
      .iterate(from)(d => d.withDayOfMonth(1).plusMonths(1))
      .takeWhile(d => !d.isAfter(to))
      .map { start =>
        val monthEnd = start.withDayOfMonth(start.lengthOfMonth)
        (start, if monthEnd.isAfter(to) then to else monthEnd)
      }
      .toList

  // JSON numbers, with null meaning "missing"
  private def numbers(v: ujson.Value): List[Option[Double]] =
    v.arr.toList.map(x => if x.isNull then None else Some(x.num))

  private def times(json: ujson.Value): List[Instant] =
    json("unix_seconds").arr.toList.map(t => Instant.ofEpochSecond(t.num.toLong))

  // Pure: JSON text in, price per timestamp out
  def parsePrices(zone: Zone, body: String): Either[FetchError, TreeMap[Instant, Option[Double]]] =
    Try {
      val json = ujson.read(body)
      val ts = times(json)
      val prices = numbers(json("price"))
      require(ts.size == prices.size, s"${ts.size} timestamps but ${prices.size} prices")
      ts.zip(prices).collectFirst { case (t, Some(p)) if !Api.plausible(p) => (t, p) }
        .foreach((t, p) => throw IllegalArgumentException(s"implausible price $p €/MWh at $t"))
      TreeMap.from(ts.zip(prices))
    }.toEither.left.map(e => FetchError.BadJson(zone, e.getMessage))

  // Pure: JSON text in, generation and load series out
  def parsePower(zone: Zone, body: String): Either[FetchError, Power] =
    Try {
      val json = ujson.read(body)
      val ts = times(json)
      val series = json("production_types").arr.toList.map { s =>
        val name = s("name").str
        val values = numbers(s("data"))
        require(values.size == ts.size, s"'$name' has ${values.size} values for ${ts.size} timestamps")
        name -> values
      }.toMap
      // Load and residual load must exist for every country; zeros there would be wrong
      List(Load, ResidualLoad).foreach(n => require(series.contains(n), s"series '$n' is missing"))
      Power(ts, series)
    }.toEither.left.map(e => FetchError.BadJson(zone, e.getMessage))

  // Join prices and power into one row per timestamp.
  // A price is valid for its whole product period: before 1 Oct 2025 the day-ahead
  // market traded hours, so one hourly price covers all four 15-minute slots of that hour.
  def join(prices: TreeMap[Instant, Option[Double]], power: Power): List[Slot] =
    val priceSeconds = prices.keys.toList
      .sliding(2)
      .collect { case List(a, b) => b.getEpochSecond - a.getEpochSecond }
      .minOption
      .getOrElse(900L)

    def priceAt(t: Instant): Option[Double] =
      prices.rangeTo(t).lastOption.flatMap { (start, price) =>
        if t.getEpochSecond - start.getEpochSecond < priceSeconds then price else None
      }

    val powerIndex = power.times.zipWithIndex.toMap
    (prices.keySet ++ power.times).toList.sortBy(_.getEpochSecond).map { t =>
      def p(name: String) = powerIndex.get(t).flatMap(power.value(name, _))
      Slot(t, priceAt(t), p(Load), p(ResidualLoad), p(Solar), p(WindOnshore), p(WindOffshore))
    }

  // Download a range month by month and save each month as soon as it arrives,
  // so a failure later on keeps everything fetched before it.
  // Returns how many slots were downloaded, or the first error.
  def collect(zone: Zone, from: LocalDate, to: LocalDate, store: Store): IO[Either[String, Int]] =
    months(from, to).foldLeftM(Right(0): Either[String, Int]) {
      case (Right(count), (start, end)) =>
        fetchRange(zone, start, end).flatMap {
          case Right(slots) =>
            IO.println(s"  ${zone.code} $start..$end: ${slots.size} slots") >>
              store.save(zone, slots).map(_.map(_ => count + slots.size))
          case Left(err)    => IO.pure(Left(s"$start..$end: ${err.message}"))
        }
      case (failed, _) => IO.pure(failed)
    }

  // Prices for one day if they are already published (the day-ahead auction result
  // comes out around 13:00 the day before). HTTP 404 means "not published yet".
  def fetchPublishedPrices(zone: Zone, d: LocalDate): IO[Either[FetchError, Option[List[Slot]]]] =
    politely(
      Api.get(zone, uri"https://api.energy-charts.info/price?bzn=${zone.code}&start=${d.toString}&end=${d.toString}")
        .map(_.flatMap(parsePrices(zone, _)))
    ).map {
      case Left(FetchError.Http(_, 404))         => Right(None)
      case Left(err)                             => Left(err)
      case Right(prices) if prices.isEmpty       => Right(None)
      case Right(prices)                         => Right(Some(join(prices, Power(Nil, Map.empty))))
    }
