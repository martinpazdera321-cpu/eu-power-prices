package power

import java.time.{Instant, LocalDate}

// SHAPE MIX: the mix, weighted by how well each forecast got the day's SHAPE right.
//
// The second try at decision-focused weights (ProfitMix.scala was the first: tuning on battery
// profit itself was too noisy and lost). A battery earns from the ups and downs within the day,
// not from the day's average level. So the shape error ignores the level:
//
//   shape error = average over the slots of | (forecast - forecast's day mean) - (real - real day mean) |
//
// A forecast that is 50 € too high in every slot has shape error 0: the battery would make the
// same plan. Unlike profit, it still averages 96 quarter-hours a day, so it is nearly as steady
// as the price error the mix uses.
//
// Everything else is exactly the mix (Combine.scala): Bates-Granger weights 1 / error² over the
// previous `Combine.Window` days, equal weights with fewer than `Combine.MinDays`. So the
// backtest compares one thing only: shape error vs price error as the weighting target.
//
// In the backtest command it is scored like any method. In the daily run it is a SHADOW: its forecast
// is logged and scored in the track record, but the battery never trades on it, and the dashboard
// doesn't show it. After a month or two, the live record says whether its backtest edge was real.
object ShapeMix:
  import Fundamentals.mean

  val Name = Method.ShapeMix

  def shapeError(forecast: List[PricePoint], actual: Map[Instant, Double]): Option[Double] =
    val pairs = forecast.flatMap(p => actual.get(p.time).map(p.eurPerMwh -> _))
    Option.when(pairs.nonEmpty) {
      val (fm, am) = (mean(pairs.map(_._1)), mean(pairs.map(_._2)))
      mean(pairs.map((f, a) => math.abs((f - fm) - (a - am))))
    }

  // Bates-Granger weights from the shape errors of the days in `window`
  def weights(errors: Map[(Method, LocalDate), Double], window: List[LocalDate]): Map[Method, Double] =
    val byMethod = Combine.Inputs.map(m => m -> window.flatMap(d => errors.get((m, d))))
    val raw =
      if byMethod.forall((_, es) => es.size >= Combine.MinDays && es.sum > 0) then
        byMethod.map((m, es) => m -> 1 / math.pow(mean(es), 2))
      else Combine.Inputs.map(_ -> 1.0)
    val total = raw.map(_._2).sum
    raw.map((m, w) => m -> w / total).toMap

  // replay: per day, the real prices and each method's forecast (as built in Backtest)
  def scores(
      zone: Zone,
      replay: List[(LocalDate, Map[Instant, Double], List[(Method, List[PricePoint])])],
      battery: Battery
  ): List[DayScore] =
    val errors = errorsOf(replay)
    replay.flatMap { (d, prices, forecasts) =>
      Combine.mix(Combine.inputsOf(forecasts.map((m, f) => m -> Right(f))), weightsFor(errors, d)).toOption
        .flatMap(TrackRecord.scoreDay(zone, Name, d, _, prices, battery))
    }

  // Each input method's shape error on each replayed day
  def errorsOf(replay: List[(LocalDate, Map[Instant, Double], List[(Method, List[PricePoint])])]): Map[(Method, LocalDate), Double] =
    (for
      (d, prices, forecasts) <- replay
      (m, f)                 <- forecasts if Combine.Inputs.contains(m)
      e                      <- shapeError(f, prices)
    yield (m, d) -> e).toMap

  // Weights for forecasting day d: from the `Combine.Window` days before it
  def weightsFor(errors: Map[(Method, LocalDate), Double], d: LocalDate): Map[Method, Double] =
    val window = errors.keySet.map(_._2).filter(x => x.isBefore(d) && !x.isBefore(d.minusDays(Combine.Window))).toList
    weights(errors, window)
