package power

import java.time.LocalDate

// RISK: is the profit steady, or did a few lucky days carry it?
// The classic portfolio measures, applied to the battery's daily profit and loss (P&L):
//
//   volatility    how much daily profit swings (standard deviation), annualized x sqrt(365)
//   Sharpe ratio  profit per year / volatility per year. Higher = steadier money.
//   drawdown      how far cumulative profit fell from its previous peak. The worst
//                 stretch you'd have to sit through.
//
// One difference from stock returns: a battery's daily profit isn't reinvested, it just
// adds up. So cumulative P&L is a running SUM, not a compounded product (1+r)(1+r)...
// Compounding euro amounts would overstate the result.

final case class RiskStats(
    zone: Zone,
    method: String,
    days: Int,
    totalEur: Double,
    perYearEur: Double,       // average daily P&L x 365
    volatilityPerYear: Double, // standard deviation of daily P&L x sqrt(365)
    sharpe: Option[Double],   // perYear / volatilityPerYear (no risk-free rate: there is no capital invested here)
    maxDrawdownEur: Double,   // <= 0: largest fall of cumulative P&L from its previous peak
    losingDays: Int,
    worstDayEur: Double
)

object Risk:

  val DaysPerYear = 365.0

  // Sample standard deviation (divides by n - 1, like pandas' .std())
  def stdev(xs: Seq[Double]): Double =
    if xs.size < 2 then 0.0
    else
      val m = xs.sum / xs.size
      math.sqrt(xs.map(x => (x - m) * (x - m)).sum / (xs.size - 1))

  // Largest fall from a running peak of the cumulative sum (0 if it never falls)
  def maxDrawdown(pnl: Seq[Double]): Double =
    val cumulative = pnl.scanLeft(0.0)(_ + _)
    val peaks = cumulative.scanLeft(Double.NegativeInfinity)(math.max).tail
    cumulative.zip(peaks).map((c, p) => c - p).minOption.getOrElse(0.0)

  def stats(zone: Zone, method: String, daily: Seq[(LocalDate, Double)]): Option[RiskStats] =
    val pnl = daily.sortBy(_._1.toEpochDay).map(_._2)
    Option.when(pnl.nonEmpty) {
      val perYear = pnl.sum / pnl.size * DaysPerYear
      val vol = stdev(pnl) * math.sqrt(DaysPerYear)
      RiskStats(zone, method, pnl.size, pnl.sum, perYear, vol, Option.when(vol > 0)(perYear / vol),
        maxDrawdown(pnl), pnl.count(_ < 0), pnl.min)
    }

  def of(scores: List[DayScore]): List[RiskStats] =
    scores
      .groupBy(s => (s.zone, s.method))
      .toList
      .flatMap { case ((zone, method), ss) => stats(zone, method, ss.map(s => s.day -> s.earned)) }
      .sortBy(r => (r.zone.ordinal, r.method))
