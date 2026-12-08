package power

import java.time.LocalDate

// COMBINE: a forecast that is a weighted average of the others ("mix").
//
// Two forecasts that make different mistakes partly cancel each other out when averaged.
// Naive copies yesterday (good at the daily shape, blind to tomorrow's weather);
// the weather model knows the wind and sun (but its curve is blocky); LEAR is a statistical
// model of both. Together they may beat each one. (Adding LEAR made the mix's price error
// significantly smaller in CZ, AT and PL over 90 days; the profit gain was not significant.) This is one of the most reliable findings in forecasting (Bates & Granger 1969).
//
// Weights (Bates-Granger): each method counts in proportion to 1 / error², using its
// average price error over the last `Window` days before the day being forecast. A method
// that has been twice as accurate gets four times the weight. Without enough track record,
// every method counts the same (plain average, which is famously hard to beat).
//
// Whether the mix really beats its parts is not assumed: the Significance test checks it.
object Combine:
  import Fundamentals.mean

  val Mix = Method.Mix
  val Inputs: List[Method] = List(Forecast.Naive, Forecast.FromWeather, Lear.Name) // methods with a backtest record
  val Window = 14   // days of track record behind the weights
  val MinDays = 3   // fewer days than this: equal weights

  // Weights per method for forecasting day `d` of `zone`, from scores of days before `d` only
  def weights(scores: List[DayScore], zone: Zone, d: LocalDate, methods: List[Method] = Inputs): Map[Method, Double] =
    val from = d.minusDays(Window)
    val errors = methods.map { m =>
      m -> scores.filter(s => s.zone == zone && s.method == m && s.day.isBefore(d) && !s.day.isBefore(from)).map(_.avgError)
    }
    val raw =
      if errors.forall((_, es) => es.size >= MinDays && es.sum > 0) then errors.map((m, es) => m -> 1 / math.pow(mean(es), 2))
      else methods.map(_ -> 1.0)
    val total = raw.map(_._2).sum
    raw.map((m, w) => m -> w / total).toMap

  // The mix's inputs from all of a day's forecasts. The live run and the backtest both use this,
  // so they always mix the same methods (they once didn't: the live mix left out LEAR).
  def inputsOf(forecasts: Iterable[(Method, Either[String, List[PricePoint]])]): Map[Method, List[PricePoint]] =
    forecasts.collect { case (m, Right(f)) if Inputs.contains(m) => m -> f }.toMap

  // Weighted average of the forecasts that are available, slot by slot.
  // Needs at least two methods; weights are rescaled over the methods present.
  def mix(forecasts: Map[Method, List[PricePoint]], weights: Map[Method, Double]): Either[String, List[PricePoint]] =
    val used = forecasts.filter((m, _) => weights.get(m).exists(_ > 0))
    if used.size < 2 then
      Left(s"needs two forecasts to mix (${Inputs.mkString(" + ")}), has ${if used.isEmpty then "none" else used.keys.toList.sorted.mkString(", ")}")
    else
      val total = used.keys.toList.map(weights).sum
      val maps = used.map((m, ps) => m -> ps.map(p => p.time -> p.eurPerMwh).toMap)
      val times = used.values.head.map(_.time)
      if !maps.values.forall(mp => times.forall(mp.contains)) then Left("the forecasts to mix cover different slots")
      else Right(times.map(t => PricePoint(t, maps.map((m, mp) => weights(m) / total * mp(t)).sum)))

  def describe(w: Map[Method, Double]): String =
    w.toList.sortBy(-_._2).map((m, x) => f"$m ${x * 100}%.0f%%").mkString(", ")
