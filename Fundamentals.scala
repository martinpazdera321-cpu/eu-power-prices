package power

import cats.syntax.all.*

import java.time.{Instant, LocalDate, ZoneId}
import java.time.temporal.ChronoUnit.DAYS

// What explains a zone's price. Small, well-connected markets (CZ, AT) follow the
// whole region; a market with weaker links to its neighbours (PL) follows its own.
enum Driver(val label: String):
  case Own extends Driver("own residual load")
  case Regional extends Driver("regional residual load (CZ+DE+AT+PL)")

// One observation: residual load (MW) of the chosen driver, and the price that came with it
final case class Sample(time: Instant, driverMw: Double, price: Double)

// A merit-order curve: the typical price at each level of residual load.
// Between knots the price is interpolated; outside them it stays flat.
final case class Curve(knots: Vector[(Double, Double)]):
  def price(mw: Double): Double =
    val i = knots.indexWhere(_._1 >= mw)
    if i == 0 then knots.head._2
    else if i < 0 then knots.last._2
    else
      val (x0, y0) = knots(i - 1)
      val (x1, y1) = knots(i)
      if x1 == x0 then y1 else y0 + (y1 - y0) * (mw - x0) / (x1 - x0)

// Average absolute error of the model and of two naive guesses, in EUR/MWh
final case class Score(slots: Int, model: Double, yesterday: Double, lastWeek: Double)

// Actual vs fundamental price for one hour
final case class HourCheck(hour: Int, actual: Double, fundamental: Double):
  def gap: Double = actual - fundamental

// Fundamental model: price explained by residual load (demand minus wind and solar).
// Plants are dispatched cheapest first, so the more residual load there is,
// the more expensive the last plant needed, and the higher the price.
object Fundamentals:

  val Market: ZoneId = ZoneId.of("Europe/Prague")
  val Bins = 20

  def day(t: Instant): LocalDate = t.atZone(Market).toLocalDate

  def median(xs: Seq[Double]): Double =
    val s = xs.sorted
    val n = s.size
    if n % 2 == 1 then s(n / 2) else (s(n / 2 - 1) + s(n / 2)) / 2

  def mean(xs: Seq[Double]): Double = xs.sum / xs.size

  // Fit a curve to (residual load, price) points: sort by residual load, cut into
  // equal-sized bins and take the median of each. Medians ignore the odd price spike.
  // The curve is then made non-decreasing: more residual load never makes power cheaper.
  def fit(points: Seq[(Double, Double)], bins: Int = Bins): Option[Curve] =
    if points.size < bins * 4 then None
    else
      val sorted = points.sortBy(_._1).toVector
      val n = sorted.size
      val raw = (0 until bins).toVector.map { b =>
        val bin = sorted.slice(b * n / bins, (b + 1) * n / bins)
        (median(bin.map(_._1)), median(bin.map(_._2)))
      }
      val rising = raw.tail.scanLeft(raw.head) { case ((_, prev), (x, y)) => (x, math.max(prev, y)) }
      Some(Curve(rising))

  // Build the samples for a zone. Only slots with both a price and residual load count.
  // Remembered for the history it was built from: a backtest asks for the same samples
  // once per day per zone, and building them walks the whole history each time.
  def samples(zone: Zone, driver: Driver, history: Map[Zone, List[Slot]]): Vector[Sample] =
    SampleMemo(history, zone, driver)(buildSamples(zone, driver, history))

  private object SampleMemo:
    private var source: AnyRef = null // the history the memo belongs to (compared by identity)
    private val memo = scala.collection.mutable.Map.empty[(Zone, Driver), Vector[Sample]]
    def apply(history: Map[Zone, List[Slot]], zone: Zone, driver: Driver)(build: => Vector[Sample]): Vector[Sample] =
      synchronized {
        if !(source eq history) then
          source = history
          memo.clear()
        memo.getOrElseUpdate((zone, driver), build)
      }

  private def buildSamples(zone: Zone, driver: Driver, history: Map[Zone, List[Slot]]): Vector[Sample] =
    driver match
      case Driver.Own =>
        history(zone).toVector.flatMap(s => (s.residualLoadMw, s.price).mapN(Sample(s.time, _, _)))
      case Driver.Regional =>
        val residual = history.view.mapValues(_.flatMap(s => s.residualLoadMw.map(s.time -> _)).toMap).toMap
        history(zone).toVector.flatMap { s =>
          for
            price <- s.price
            loads <- Zone.values.toList.traverse(z => residual.get(z).flatMap(_.get(s.time)))
          yield Sample(s.time, loads.sum, price)
        }

  // The samples of the `trainDays` days before `target`
  private def trainingFor(target: LocalDate, trainDays: Int, byDay: Map[LocalDate, Vector[Sample]]) =
    (1 to trainDays).toVector.flatMap(k => byDay.getOrElse(target.minusDays(k), Vector.empty))

  // Walk-forward backtest: every test day is predicted with a curve fitted only on
  // the days before it, exactly as if we had run the model on that morning.
  // The model gets the actual residual load of the day, so this measures how well
  // fundamentals explain prices; a real forecast must also forecast the residual load.
  def backtest(samples: Vector[Sample], trainDays: Int, testDays: Int): Option[Score] =
    val byDay = samples.groupBy(s => day(s.time))
    val priceAt = samples.map(s => s.time -> s.price).toMap
    val testSet = byDay.keys.toVector.sortBy(_.toEpochDay).takeRight(testDays)
    val errors = testSet.flatMap { d =>
      fit(trainingFor(d, trainDays, byDay).map(s => (s.driverMw, s.price))).toVector.flatMap { curve =>
        byDay(d).flatMap { s =>
          for
            yesterday <- priceAt.get(s.time.minus(1, DAYS))
            lastWeek  <- priceAt.get(s.time.minus(7, DAYS))
          yield (
            math.abs(curve.price(s.driverMw) - s.price),
            math.abs(yesterday - s.price),
            math.abs(lastWeek - s.price)
          )
        }
      }
    }
    Option.when(errors.nonEmpty)(
      Score(errors.size, mean(errors.map(_._1)), mean(errors.map(_._2)), mean(errors.map(_._3)))
    )

  // The curve as of the start of `target`, fitted on the days before it
  def curveFor(samples: Vector[Sample], target: LocalDate, trainDays: Int): Option[Curve] =
    val byDay = samples.groupBy(s => day(s.time))
    fit(trainingFor(target, trainDays, byDay).map(s => (s.driverMw, s.price)))

  // Hour by hour: what the price was vs what fundamentals said it should be
  def check(samples: Vector[Sample], target: LocalDate, curve: Curve): List[HourCheck] =
    samples
      .filter(s => day(s.time) == target)
      .groupBy(_.time.atZone(Market).getHour)
      .toList
      .sortBy(_._1)
      .map((hour, ss) => HourCheck(hour, mean(ss.map(_.price)), mean(ss.map(s => curve.price(s.driverMw)))))

// Everything the model says about one zone
final case class ZoneModel(
    zone: Zone,
    driver: Driver,                 // the driver that explained prices best
    scores: List[(Driver, Score)],  // backtest of every driver
    curve: Option[Curve],           // today's curve, fitted on the days before today
    checkedDay: LocalDate,          // last complete day in the data
    hours: List[HourCheck]          // that day: actual vs fundamental, hour by hour
)

object ZoneModel:

  // Try every driver, keep the one with the smallest backtest error.
  // Today is left out: its generation data is still incomplete.
  def analyse(zone: Zone, history: Map[Zone, List[Slot]], today: LocalDate, trainDays: Int, testDays: Int): Option[ZoneModel] =
    import Fundamentals.*
    val byDriver = Driver.values.toList.map { d =>
      d -> samples(zone, d, history).filter(s => day(s.time).isBefore(today))
    }
    val scores = byDriver.flatMap((d, ss) => backtest(ss, trainDays, testDays).map(d -> _))
    scores.minByOption(_._2.model).flatMap { (best, _) =>
      val ss = byDriver.toMap.apply(best)
      ss.map(s => day(s.time)).maxByOption(_.toEpochDay).map { lastDay =>
        // The check uses a curve fitted only on days before the checked day
        val hours = curveFor(ss, lastDay, trainDays).toList.flatMap(check(ss, lastDay, _))
        ZoneModel(zone, best, scores, curveFor(ss, today, trainDays), lastDay, hours)
      }
    }
