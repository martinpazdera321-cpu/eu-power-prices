package power

import java.time.{Instant, LocalDate}

// PROFIT MIX: the mix, with its weights chosen for battery profit instead of price accuracy.
//
// The usual mix (Combine.scala) weights each forecast by 1 / error²: the more accurate, the more
// weight. But a battery does not earn from an accurate price level; it earns from getting the
// ORDER of the hours right (charge in the cheapest, sell in the dearest). Over 30 days in PL,
// lear and mix had the same price error, yet mix earned 13 € a day more, for real (DM test).
// So accuracy is the wrong target. This is "decision-focused" forecasting (predict-then-optimize):
// judge a forecast by the decision it leads to, not by how close its numbers are.
//
// How the weights are chosen, for each day d:
//   1. Every weight set on a 10% grid over naive, weather and lear (66 sets, e.g. 20/30/50).
//   2. For each of the `Combine.Window` days before d: blend the forecasts with those weights,
//      let the battery plan on the blend, and score the plan at that day's REAL prices.
//   3. Take the weight set that earned the most over those days, and use it on day d.
// Only days before d are used, as for every other method, so the backtest stays honest.
//
// Research only: it runs in the `backtest` command, not in the daily run, until the
// Diebold-Mariano test shows it earns more than the mix for real.
object ProfitMix:

  val Name = Method.ProfitMix
  val Inputs: List[Method] = Combine.Inputs
  val Steps = 10 // grid resolution: weights in steps of 1/Steps

  // Every way to split 100% over the inputs in steps of 10%
  val Grid: Vector[Map[Method, Double]] =
    def splits(n: Int, left: Int): List[List[Int]] =
      if n == 1 then List(List(left))
      else (0 to left).toList.flatMap(k => splits(n - 1, left - k).map(k :: _))
    splits(Inputs.size, Steps).map(ks => Inputs.zip(ks.map(_.toDouble / Steps)).toMap).toVector

  val Equal: Map[Method, Double] = Inputs.map(_ -> 1.0 / Inputs.size).toMap

  // Blend slot by slot. Unlike Combine.mix, a weight may be 0 or 100%, so all inputs must be there.
  def blend(forecasts: Map[Method, List[PricePoint]], w: Map[Method, Double]): Option[List[PricePoint]] =
    Option.when(Inputs.forall(forecasts.contains)) {
      val maps = Inputs.map(m => m -> forecasts(m).map(p => p.time -> p.eurPerMwh).toMap).toMap
      val times = forecasts(Inputs.head).map(_.time)
      Option.when(times.forall(t => Inputs.forall(m => maps(m).contains(t)))) {
        times.map(t => PricePoint(t, Inputs.map(m => w(m) * maps(m)(t)).sum))
      }
    }.flatten

  // The weight set that earned the most over `days` (needs at least Combine.MinDays of them)
  def bestWeights(earned: Map[(LocalDate, Int), Double], days: List[LocalDate]): Map[Method, Double] =
    val usable = days.filter(d => Grid.indices.forall(i => earned.contains((d, i))))
    if usable.size < Combine.MinDays then Equal
    else Grid(Grid.indices.maxBy(i => usable.map(d => earned((d, i))).sum))

  // replay: per day, the real prices and each method's forecast (as built in Backtest)
  def scores(
      zone: Zone,
      replay: List[(LocalDate, Map[Instant, Double], List[(Method, List[PricePoint])])],
      battery: Battery
  ): List[DayScore] =
    // What every weight set would have earned on every day: computed once, reused by later days
    val earned: Map[(LocalDate, Int), Double] =
      Backtest.parallel(replay) { (d, prices, forecasts) =>
        Grid.indices.toList.flatMap { i =>
          blend(forecasts.toMap, Grid(i))
            .flatMap(TrackRecord.scoreDay(zone, Name, d, _, prices, battery))
            .map(sc => (d, i) -> sc.earned)
        }
      }.flatten.toMap
    replay.flatMap { (d, prices, forecasts) =>
      val window = replay.map(_._1).filter(x => x.isBefore(d) && !x.isBefore(d.minusDays(Combine.Window)))
      blend(forecasts.toMap, bestWeights(earned, window))
        .flatMap(TrackRecord.scoreDay(zone, Name, d, _, prices, battery))
    }
