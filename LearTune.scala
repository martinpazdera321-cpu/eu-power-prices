package power

import cats.effect.IO
import cats.syntax.all.*

import java.time.LocalDate

// Chooses LEAR's smoothing on VALIDATION days, before the backtest judges it.
//
// Picking a setting by looking at the same days the backtest scores would make the
// backtest look better than the model really is (overfitting to the test). So the choice
// is made on earlier days the 90-day backtest never sees, and the winner is written into
// Lear.Smoothing by hand. The backtest is then run once to judge it.
object LearTune:

  val Candidates: List[Lear.Smooth] =
    List(Lear.Smooth.None, Lear.Smooth.Moving(3), Lear.Smooth.Moving(5), Lear.Smooth.Moving(9), Lear.Smooth.Moving(13), Lear.Smooth.Moving(17), Lear.Smooth.Moving(25), Lear.Smooth.Hourly)

  final case class Row(zone: Zone, smooth: Lear.Smooth, days: Int, avgError: Double, earned: Double, possible: Double)

  // Every candidate scored on the same days with the same raw LEAR forecasts
  def run(history: Map[Zone, List[Slot]], weather: Map[Zone, List[WeatherRow]], from: LocalDate, to: LocalDate, s: Settings): List[Row] =
    val zones = Pipeline.zones
    val days = Iterator.iterate(from)(_.plusDays(1)).takeWhile(!_.isAfter(to)).toList
    val models = zones.map(z => z -> WeatherModel(z, history(z), weather.getOrElse(z, Nil))).toMap
    val real = Lear.actualExo(history)
    val lear = zones.map(z => z -> Lear.Model(z, history, real)).toMap
    val scores = days.flatMap { d =>
      val hourly = zones.flatMap(z => models(z).predict(d, s.trainDays).toOption.map(z -> _)).toMap
      Option.when(hourly.size == zones.size)(Lear.forecastExo(hourly)).toList.flatMap { exo =>
        zones.flatMap { z =>
          (lear(z).raw(d, exo.getOrElse(z, Map.empty)).toOption, Pipeline.realPrices(z, d, history)).tupled.toList.flatMap { (f, actual) =>
            val prices = actual.map(p => p.time -> p.eurPerMwh).toMap
            Candidates.flatMap(c => TrackRecord.scoreDay(z, c.label, d, Lear.smooth(f, c), prices, s.battery).map(c -> _))
          }
        }
      }
    }
    scores.groupBy((c, sc) => (sc.zone, c)).toList.map { case ((z, c), xs) =>
      val ss = xs.map(_._2)
      Row(z, c, ss.size, Fundamentals.mean(ss.map(_.avgError)), ss.map(_.earned).sum, ss.map(_.possible).sum)
    }.sortBy(r => (r.zone.ordinal, Candidates.indexOf(r.smooth)))

  def report(rows: List[Row], from: LocalDate, to: LocalDate): String =
    val head = f"  ${"Zone"}%-6s ${"Smoothing"}%-44s ${"Days"}%5s ${"Avg err"}%8s ${"Earned"}%9s ${"Capture"}%8s"
    val lines = rows.map(r => f"  ${r.zone.code}%-6s ${r.smooth.label}%-44s ${r.days}%5d ${r.avgError}%8.1f ${r.earned}%9.0f ${r.earned / r.possible * 100}%7.1f%%")
    val total = Candidates.map(c => c -> rows.filter(_.smooth == c).map(_.earned).sum)
    val best = total.maxBy(_._2)._1
    (s"LEAR smoothing on validation days $from .. $to (not part of the 90-day backtest):" :: head :: lines).mkString("\n") +
      "\n\n  Earned, all four zones: " + total.map((c, e) => f"${c.label} ${e}%.0f €").mkString(", ") +
      s"\n  Best on validation: ${best.label}"
