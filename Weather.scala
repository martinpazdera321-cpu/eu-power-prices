package power

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.Path
import java.time.{Instant, LocalDate, LocalDateTime, ZoneOffset}
import scala.util.Try

// WEATHER: forecasts for a handful of places per country, from Open-Meteo (free, no key).
// Kept apart from the price/generation history: its own module, its own folder (data/weather/).
//
// Honest by design: the history stores the forecast as it was issued THE DAY BEFORE
// (Open-Meteo "previous runs"), which is exactly what we have when forecasting tomorrow.
// Training on what the weather really did would make the backtest look better than reality.

// A place whose weather drives a country's power: land points (demand, solar, onshore wind)
// or offshore points (offshore wind farms)
final case class WeatherPoint(name: String, lat: Double, lon: Double, offshore: Boolean = false)

// One hour of forecast weather at one point
final case class WeatherRow(time: Instant, point: String, temperatureC: Double, windMs: Double, radiationWm2: Double)

object Weather:

  // Spread over where the wind farms, solar parks and people are
  def points(zone: Zone): List[WeatherPoint] = zone match
    case Zone.DE => List(
        WeatherPoint("DE-north", 53.6, 9.9), WeatherPoint("DE-northeast", 53.5, 12.5),
        WeatherPoint("DE-east", 51.8, 13.5), WeatherPoint("DE-center", 51.0, 10.5),
        WeatherPoint("DE-west", 51.5, 7.5), WeatherPoint("DE-southwest", 48.8, 9.0),
        WeatherPoint("DE-southeast", 48.5, 11.8),
        WeatherPoint("DE-northsea", 54.4, 6.3, offshore = true), WeatherPoint("DE-baltic", 54.7, 13.9, offshore = true)
      )
    case Zone.CZ => List(
        WeatherPoint("CZ-prague", 50.1, 14.4), WeatherPoint("CZ-north", 50.7, 15.0),
        WeatherPoint("CZ-brno", 49.2, 16.6), WeatherPoint("CZ-south", 49.0, 14.5)
      )
    case Zone.AT => List(
        WeatherPoint("AT-vienna", 48.2, 16.4), WeatherPoint("AT-burgenland", 47.8, 16.8),
        WeatherPoint("AT-linz", 48.3, 14.3), WeatherPoint("AT-salzburg", 47.8, 13.0),
        WeatherPoint("AT-graz", 47.1, 15.4)
      )
    case Zone.PL => List(
        WeatherPoint("PL-warsaw", 52.2, 21.0), WeatherPoint("PL-pomerania", 54.3, 17.0),
        WeatherPoint("PL-west", 52.4, 16.9), WeatherPoint("PL-silesia", 50.3, 18.7),
        WeatherPoint("PL-east", 51.2, 22.6), WeatherPoint("PL-baltic", 55.0, 18.0, offshore = true)
      )

  private val Variables = List("temperature_2m", "wind_speed_100m", "shortwave_radiation")

  // Pure: Open-Meteo JSON (one location = object, several = list) -> rows. Hours with a gap are dropped.
  def parse(zone: Zone, body: String, suffix: String): Either[FetchError, List[WeatherRow]] =
    Try {
      val json = ujson.read(body)
      val locations = json match
        case ujson.Arr(items) => items.toList
        case one              => List(one)
      val pts = points(zone)
      require(locations.size == pts.size, s"asked for ${pts.size} places, got ${locations.size}")
      locations.zip(pts).flatMap { (loc, pt) =>
        val h = loc("hourly")
        val times = h("time").arr.map(t => LocalDateTime.parse(t.str).toInstant(ZoneOffset.UTC))
        val cols = Variables.map(v => h(v + suffix).arr)
        times.indices.toList.flatMap { i =>
          val values = cols.map(_(i))
          Option.when(values.forall(!_.isNull))(
            WeatherRow(times(i), pt.name, values(0).num, values(1).num, values(2).num)
          )
        }
      }
    }.toEither.left.map(e => FetchError.BadJson(zone, e.getMessage))

  private def query(zone: Zone, suffix: String, from: LocalDate, to: LocalDate): String =
    val pts = points(zone)
    List(
      "latitude=" + pts.map(_.lat).mkString(","),
      "longitude=" + pts.map(_.lon).mkString(","),
      "hourly=" + Variables.map(_ + suffix).mkString(","),
      s"start_date=$from", s"end_date=$to", "wind_speed_unit=ms", "timezone=UTC"
    ).mkString("&")

  private def fetch(zone: Zone, base: String, suffix: String, from: LocalDate, to: LocalDate) =
    History.politely(
      Api.get(zone, sttp.model.Uri.unsafeParse(s"$base?${query(zone, suffix, from, to)}")).map(_.flatMap(parse(zone, _, suffix)))
    )

  // Past days: the forecasts issued one day ahead (what we would have known then)
  def fetchHistory(zone: Zone, from: LocalDate, to: LocalDate): IO[Either[FetchError, List[WeatherRow]]] =
    fetch(zone, "https://previous-runs-api.open-meteo.com/v1/forecast", "_previous_day1", from, to)

  // Tomorrow: today's forecast
  def fetchForecast(zone: Zone, d: LocalDate): IO[Either[FetchError, List[WeatherRow]]] =
    fetch(zone, "https://api.open-meteo.com/v1/forecast", "", d, d)

  // Download a range month by month and save each month as it arrives
  def collect(zone: Zone, from: LocalDate, to: LocalDate, store: WeatherStore): IO[Either[String, Int]] =
    History.months(from, to).foldLeftM(Right(0): Either[String, Int]) {
      case (Right(n), (start, end)) =>
        fetchHistory(zone, start, end).flatMap {
          case Right(rows) => store.save(zone, rows).map(_.map(_ => n + rows.size))
          case Left(err)   => IO.pure(Left(s"weather $start..$end: ${err.message}"))
        }
      case (failed, _) => IO.pure(failed)
    }

// Weather on disk: data/weather/CZ.csv etc., one row per hour and place
final class WeatherStore(dir: Path):

  def file(zone: Zone): Path = dir.resolve(s"$zone.csv")

  def load(zone: Zone): IO[Either[String, List[WeatherRow]]] = IO.blocking(loadNow(zone))

  private def loadNow(zone: Zone): Either[String, List[WeatherRow]] =
    SafeFile.read(file(zone)).fold(Right(Nil))(text => WeatherStore.fromCsv(text).left.map(e => s"${file(zone)}: $e"))

  // New rows replace old ones for the same hour and place (SafeFile: atomic, one writer at a time)
  def save(zone: Zone, fresh: List[WeatherRow]): IO[Either[String, Unit]] =
    IO.blocking {
      SafeFile.locked(dir) {
        loadNow(zone).map(old => SafeFile.writeAtomic(file(zone), WeatherStore.toCsv(WeatherStore.merge(old, fresh))))
      }
    }.attempt.map(_.left.map(e => s"could not write ${file(zone)}: ${e.getMessage}").flatten)

object WeatherStore:
  val header = "time_utc,point,temperature_c,wind_speed_100m_ms,radiation_wm2"

  def toCsv(rows: List[WeatherRow]): String =
    (header :: rows.map(r => s"${r.time},${r.point},${r.temperatureC},${r.windMs},${r.radiationWm2}"))
      .mkString("", "\n", "\n")

  def fromCsv(text: String): Either[String, List[WeatherRow]] =
    text.linesIterator.filter(_.nonEmpty).toList match
      case Nil => Right(Nil)
      case first :: _ if first != header => Left(s"unexpected header: $first")
      case _ :: rows =>
        rows.zipWithIndex.traverse { (line, i) =>
          Try {
            val f = line.split(",", -1)
            require(f.length == 5, s"expected 5 columns, found ${f.length}")
            WeatherRow(Instant.parse(f(0)), f(1), f(2).toDouble, f(3).toDouble, f(4).toDouble)
          }.toEither.left.map(e => s"line ${i + 2}: ${e.getMessage}")
        }

  def merge(old: List[WeatherRow], fresh: List[WeatherRow]): List[WeatherRow] =
    (old.map(r => (r.time, r.point) -> r).toMap ++ fresh.map(r => (r.time, r.point) -> r)).values.toList
      .sortBy(r => (r.time.getEpochSecond, r.point))
