package power

import cats.syntax.all.*

import java.time.{DayOfWeek, Instant, LocalDate}
import java.time.temporal.ChronoUnit.HOURS

// A country's weather for one hour, averaged over its places
final case class Conditions(
    temperatureC: Double,
    radiationWm2: Double,
    onshore: Vector[Double],          // wind terms over land: average speed, speed², speed³
    offshore: Option[Vector[Double]]  // the same at sea, for countries with offshore wind
)

// Predicted MW for one hour
final case class Components(load: Double, solar: Double, windOnshore: Double, windOffshore: Double):
  def residual: Double = load - solar - windOnshore - windOffshore

// Learns how weather turns into megawatts, one country at a time:
//   wind speed  -> wind power    (grows ~ with speed³ until turbines hit full power)
//   sunshine    -> solar power   (zero at night)
//   temperature + clock -> demand (heating when cold; workday vs weekend rhythm)
// Retrained for every day on the days before it, so it follows new wind farms and
// solar parks as they come online, with no capacity data needed.
final class WeatherModel(zone: Zone, slots: List[Slot], weatherRows: List[WeatherRow]):
  import WeatherModel.*

  val weather: Map[Instant, Conditions] = conditions(zone, weatherRows)
  private val targets = targetsFor(zone)
  private val actual: List[Map[Instant, Double]] = targets.map(t => hourly(slots, t.actual))

  // Hour-by-hour prediction for day `d`, trained on the `trainDays` days before it
  def predict(d: LocalDate, trainDays: Int): Either[String, Map[Instant, Components]] =
    val hours = Forecast.slotsOf(d).map(_.truncatedTo(HOURS)).distinct
    val from = d.minusDays(trainDays)
    for
      _ <- Either.cond(hours.forall(weather.contains), (), s"${zone.code} weather forecast for $d is incomplete")
      perTarget <- targets.zip(actual).traverse { (target, observed) =>
        val train = observed.toVector.flatMap { (h, y) =>
          val day = Fundamentals.day(h)
          if day.isBefore(from) || !day.isBefore(d) then None
          else weather.get(h).flatMap(c => target.features(h, c)).map(_ -> y)
        }
        for
          _ <- Either.cond(train.size >= 24 * 14, (), s"${zone.code}: only ${train.size} hours to learn ${target.name}")
          b <- Regression.fit(train.map(_._1), train.map(_._2)).toRight(s"${zone.code}: could not fit ${target.name}")
          p <- hours.traverse(h => target.features(h, weather(h)).map(f => h -> math.max(target.floor, Regression.predict(b, f))))
                 .toRight(s"${zone.code}: missing ${target.name} inputs")
        yield p.toMap
      }
    yield hours.map { h =>
      h -> Components(perTarget(0)(h), perTarget(1)(h), perTarget(2)(h), perTarget.lift(3).fold(0.0)(_(h)))
    }.toMap

  // Predicted vs real, hour by hour, for a past day (hours where every real value is known)
  def check(d: LocalDate, trainDays: Int): List[(Components, Components)] =
    predict(d, trainDays).toOption.toList.flatMap { predicted =>
      predicted.toList.sortBy(_._1.getEpochSecond).flatMap { (h, p) =>
        actual.traverse(_.get(h)).map(a => p -> Components(a(0), a(1), a(2), a.lift(3).getOrElse(0.0)))
      }
    }

  // Residual load per 15-minute slot (each hour's prediction covers its four quarters)
  def residualLoad(d: LocalDate, trainDays: Int): Either[String, Map[Instant, Double]] =
    predict(d, trainDays).map(WeatherModel.residualBySlot(d, _))

object WeatherModel:
  import Fundamentals.{Market, mean}

  // Hourly predictions -> residual load per 15-minute slot (each hour covers its four quarters)
  def residualBySlot(d: LocalDate, hourly: Map[Instant, Components]): Map[Instant, Double] =
    Forecast.slotsOf(d).map(t => t -> hourly(t.truncatedTo(HOURS)).residual).toMap

  private final case class Target(
      name: String,
      actual: Slot => Option[Double],
      features: (Instant, Conditions) => Option[Array[Double]],
      floor: Double // predictions below this make no physical sense
  )

  private def targetsFor(zone: Zone): List[Target] =
    List(
      Target("load", _.loadMw, (t, c) => Some(loadFeatures(t, c)), 0.0),
      Target("solar", _.solarMw, (_, c) => Some(solarFeatures(c)), 0.0),
      Target("wind onshore", _.windOnshoreMw, (_, c) => Some(windFeatures(c.onshore)), 0.0)
    ) ++ Option.when(Weather.points(zone).exists(_.offshore))(
      Target("wind offshore", _.windOffshoreMw, (_, c) => c.offshore.map(windFeatures), 0.0)
    )

  // Speed, speed² and speed³ (in units of 10 m/s), averaged over places. Capped at 25 m/s,
  // where turbines shut down for safety. Averaging the cubes rather than cubing the
  // average keeps the effect of strong wind in one region.
  def windTerms(speeds: Seq[Double]): Vector[Double] =
    val s = speeds.map(v => math.min(v, 25.0) / 10)
    Vector(1, 2, 3).map(p => mean(s.map(math.pow(_, p))))

  def windFeatures(terms: Vector[Double]): Array[Double] = (1.0 +: terms).toArray

  // No constant term: no sun, no solar power
  def solarFeatures(c: Conditions): Array[Double] =
    val r = c.radiationWm2 / 1000
    Array(r, r * r)

  // One switch per hour of day, separately for workdays and weekends, plus temperature
  // (and its square: demand rises when it's cold, and a little when it's very hot)
  def loadFeatures(t: Instant, c: Conditions): Array[Double] =
    val local = t.atZone(Market)
    val weekend = local.getDayOfWeek == DayOfWeek.SATURDAY || local.getDayOfWeek == DayOfWeek.SUNDAY
    val clock = Array.fill(48)(0.0)
    clock((if weekend then 24 else 0) + local.getHour) = 1.0
    val temp = c.temperatureC / 10
    clock ++ Array(temp, temp * temp)

  // Weather per hour, only for hours where every place has data
  def conditions(zone: Zone, rows: List[WeatherRow]): Map[Instant, Conditions] =
    val pts = Weather.points(zone)
    val land = pts.filterNot(_.offshore).map(_.name).toSet
    val sea = pts.filter(_.offshore).map(_.name).toSet
    rows.groupBy(_.time).flatMap { (t, rs) =>
      val l = rs.filter(r => land(r.point))
      val o = rs.filter(r => sea(r.point))
      Option.when(l.size == land.size && o.size == sea.size)(
        t -> Conditions(
          mean(l.map(_.temperatureC)),
          mean(l.map(_.radiationWm2)),
          windTerms(l.map(_.windMs)),
          Option.when(sea.nonEmpty)(windTerms(o.map(_.windMs)))
        )
      )
    }

  // Average of each hour's quarter-hours, only where all of them are known
  def hourly(slots: List[Slot], value: Slot => Option[Double]): Map[Instant, Double] =
    slots.groupBy(_.time.truncatedTo(HOURS)).flatMap { (h, ss) =>
      val vs = ss.flatMap(value)
      Option.when(vs.nonEmpty && vs.size == ss.size)(h -> mean(vs))
    }
