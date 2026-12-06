package power

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.Path
import java.time.{Instant, LocalDate}
import scala.util.Try

// EVALUATE stage. Every forecast made before the auction closes is written down,
// and scored once the real prices are out. Over time this is the honest answer
// to "does it work?".

// One forecast price for one slot, as it was logged
final case class Logged(madeAt: Instant, zone: Zone, method: Method, time: Instant, price: Double)

// How one forecast did on one day
final case class DayScore(
    zone: Zone,
    method: Method,
    day: LocalDate,
    avgError: Double, // EUR/MWh, average over the day's slots
    earned: Double,   // battery plan made on the forecast, paid at the real prices
    possible: Double  // best plan with perfect foresight of the real prices
)

// Many days added up
final case class ScoreSummary(zone: Zone, method: Method, days: Int, avgError: Double, earned: Double, possible: Double):
  // Share of the perfect-foresight profit the forecast actually captured
  def capture: Option[Double] = Option.when(possible > 0)(earned / possible)

final class TrackRecord(file: Path):

  def load: IO[Either[String, List[Logged]]] = IO.blocking(loadNow)

  private def loadNow: Either[String, List[Logged]] =
    SafeFile.read(file).fold(Right(Nil))(text => TrackRecord.fromCsv(text).left.map(e => s"$file: $e"))

  // Add forecasts; a newer forecast for the same zone, method and slot replaces the older one.
  // SafeFile: atomic, one writer at a time. A log we can't read is never overwritten.
  def save(fresh: List[Logged]): IO[Either[String, Unit]] =
    IO.blocking {
      SafeFile.locked(file.toAbsolutePath.getParent) {
        loadNow.map(old => SafeFile.writeAtomic(file, TrackRecord.toCsv(TrackRecord.merge(old, fresh))))
      }
    }.attempt.map(_.left.map(e => s"could not write $file: ${e.getMessage}").flatten)

object TrackRecord:
  import Fundamentals.{Market, mean}

  val header = "made_at_utc,zone,method,time_utc,forecast_eur_mwh"

  // The day-ahead auction for day D closes at 12:00 (Prague time) on the day before.
  // Only forecasts made before that could have been traded, so only those count.
  def gateClosure(d: LocalDate): Instant = d.minusDays(1).atTime(12, 0).atZone(Market).toInstant

  def toCsv(rows: List[Logged]): String =
    (header :: rows.map(r =>
      List(r.madeAt, r.zone, r.method, r.time, java.math.BigDecimal.valueOf(r.price).toPlainString).mkString(",")
    )).mkString("", "\n", "\n")

  def fromCsv(text: String): Either[String, List[Logged]] =
    text.linesIterator.filter(_.nonEmpty).toList match
      case Nil => Right(Nil)
      case first :: _ if first != header => Left(s"unexpected header: $first")
      case _ :: rows =>
        rows.zipWithIndex.traverse { (line, i) =>
          Try {
            val f = line.split(",", -1)
            require(f.length == 5, s"expected 5 columns, found ${f.length}")
            val method = Method.parse(f(2)).fold(e => throw IllegalArgumentException(e), identity)
            Logged(Instant.parse(f(0)), Zone.valueOf(f(1)), method, Instant.parse(f(3)), f(4).toDouble)
          }.toEither.left.map(e => s"line ${i + 2}: ${e.getMessage}")
        }

  def merge(old: List[Logged], fresh: List[Logged]): List[Logged] =
    def key(l: Logged) = (l.zone, l.method, l.time)
    (old.map(l => key(l) -> l).toMap ++ fresh.map(l => key(l) -> l)).values.toList
      .sortBy(l => (l.time.getEpochSecond, l.zone.ordinal, l.method))

  // Score one forecast day against the real prices. None until every slot's real price is known.
  def scoreDay(
      zone: Zone,
      method: Method,
      d: LocalDate,
      forecast: List[PricePoint],
      actual: Map[Instant, Double],
      battery: Battery
  ): Option[DayScore] =
    forecast.traverse(p => actual.get(p.time).map(PricePoint(p.time, _))).flatMap { real =>
      for
        plan <- BatteryOptimizer.optimize(forecast, battery)
        best <- BatteryOptimizer.optimize(real, battery)
      yield DayScore(
        zone,
        method,
        d,
        avgError = mean(forecast.zip(real).map((f, r) => math.abs(f.eurPerMwh - r.eurPerMwh))),
        earned = BatteryOptimizer.valueAt(plan.schedule.map(_._2), real, battery),
        possible = best.profitEur
      )
    }

  // Score every logged forecast whose day now has real prices
  def scoreLog(log: List[Logged], history: Map[Zone, List[Slot]], battery: Battery): List[DayScore] =
    // Real prices per zone, built once (not once per logged day: the log grows every day)
    val prices = history.view.mapValues(_.flatMap(s => s.price.map(s.time -> _)).toMap).toMap
    log.groupBy(l => (l.zone, l.method, Fundamentals.day(l.time))).toList.flatMap { case ((zone, method, d), rows) =>
      val actual = prices.getOrElse(zone, Map.empty)
      val forecast = rows.sortBy(_.time.getEpochSecond).map(r => PricePoint(r.time, r.price))
      Option.when(forecast.size == Forecast.slotsOf(d).size)(forecast)
        .flatMap(scoreDay(zone, method, d, _, actual, battery))
    }

  def summarize(scores: List[DayScore]): List[ScoreSummary] =
    scores
      .groupBy(s => (s.zone, s.method))
      .toList
      .map { case ((zone, method), ss) =>
        ScoreSummary(zone, method, ss.size, mean(ss.map(_.avgError)), ss.map(_.earned).sum, ss.map(_.possible).sum)
      }
      .sortBy(s => (s.zone.ordinal, s.method))
