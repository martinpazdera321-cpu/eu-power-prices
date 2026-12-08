package power

// SIGNIFICANCE: is one method really better than another, or was it luck?
//
// Weather beat naive over the last 30 days. But 30 days is not much, and battery profit
// swings a lot from day to day. The Diebold-Mariano test (1995) answers exactly this:
//
//   1. For every day both methods have, take the difference:  d = (A's result) - (B's result)
//      (for profit: A's euros - B's euros; for price error: B's error - A's error,
//       so that a positive d always means "A was better that day")
//   2. Average the differences. If A is no better than B, that average is ~0 plus noise.
//   3. Divide the average by its standard error -> a t-statistic. A big value = unlikely to be noise.
//
// Two refinements, both standard:
//   - Newey-West variance: good and bad days come in streaks (weather regimes), which makes
//     a plain standard error too small. Newey-West adds the correlation between nearby days.
//   - Harvey-Leybourne-Newbold correction: with few days, judge the statistic against
//     Student's t distribution (n-1 degrees of freedom) instead of the normal one.
//
// p-value = chance of seeing a difference at least this big if the two methods were equally good.
// Below 0.05 we call the difference real ("significant"); above it, it could be luck.

final case class Comparison(
    zone: Zone,
    better: Method,   // method A, claimed better
    than: Method,     // method B
    measure: Measure, // profit (€ per day) or price error (€/MWh per slot)
    days: Int,
    meanEdge: Double, // average daily advantage of A over B (positive = A better)
    stat: Double,     // Diebold-Mariano statistic (HLN-corrected)
    pValue: Double    // two-sided
):
  def significant: Boolean = pValue < Significance.Level

object Significance:

  val Level = 0.05
  val Measures: List[Measure] = List(Measure.Profit, Measure.Error)

  // Variance of the average that allows for correlation between nearby days
  // (Bartlett-weighted Newey-West long-run variance; never negative)
  def longRunVariance(d: Seq[Double], lags: Int): Double =
    val n = d.size
    val m = d.sum / n
    val dev = d.map(_ - m).toVector
    def gamma(k: Int) = (k until n).map(t => dev(t) * dev(t - k)).sum / n
    gamma(0) + 2 * (1 to lags).map(k => (1 - k.toDouble / (lags + 1)) * gamma(k)).sum

  // Usual rule of thumb for how many neighbouring days to include (3 for 30-90 days)
  def lagsFor(n: Int): Int = math.floor(4 * math.pow(n / 100.0, 2.0 / 9)).toInt

  // Diebold-Mariano test on daily differences (one-day-ahead forecasts, h = 1).
  // None when there are too few days or no variation at all.
  def dieboldMariano(diffs: Seq[Double]): Option[(Double, Double)] =
    val n = diffs.size
    val lrv = if n >= 5 then longRunVariance(diffs, lagsFor(n)) else 0.0
    Option.when(n >= 5 && lrv > 1e-12) {
      val dm = (diffs.sum / n) / math.sqrt(lrv / n)
      val h = 1
      val hln = dm * math.sqrt((n + 1 - 2 * h + h * (h - 1).toDouble / n) / n)
      (hln, 2 * (1 - studentT(math.abs(hln), n - 1)))
    }

  // Compare method a with method b in one zone on the days both have a score
  def compare(scores: List[DayScore], zone: Zone, a: Method, b: Method, measure: Measure): Option[Comparison] =
    def byDay(m: Method) = scores.filter(s => s.zone == zone && s.method == m).map(s => s.day -> s).toMap
    val (sa, sb) = (byDay(a), byDay(b))
    val days = sa.keySet.intersect(sb.keySet).toList.sortBy(_.toEpochDay)
    val diffs = days.map { d =>
      if measure == Measure.Profit then sa(d).earned - sb(d).earned else sb(d).avgError - sa(d).avgError
    }
    dieboldMariano(diffs).map((stat, p) => Comparison(zone, a, b, measure, diffs.size, diffs.sum / diffs.size, stat, p))

  // The questions worth asking: does each real method beat naive, and does the mix beat its parts?
  val Pairs: List[(Method, Method)] = List(
    Forecast.FromWeather -> Forecast.Naive,
    Combine.Mix -> Forecast.Naive,
    Combine.Mix -> Forecast.FromWeather,
    Lear.Name -> Forecast.Naive,
    Lear.Name -> Combine.Mix,
    ProfitMix.Name -> Combine.Mix, // research: only the backtest has scores for these two
    ShapeMix.Name -> Combine.Mix
  )

  def all(scores: List[DayScore]): List[Comparison] =
    for
      zone <- Zone.values.toList
      (a, b) <- Pairs
      measure <- Measures
      c <- compare(scores, zone, a, b, measure)
    yield c

  def verdict(c: Comparison): String =
    if !c.significant then "could be luck"
    else if c.meanEdge > 0 then s"${c.better} really is better"
    else s"${c.than} really is better"

  def report(cs: List[Comparison]): String =
    if cs.isEmpty then "Is the difference real? Not enough days to test."
    else
      val head = f"  ${"Zone"}%-6s ${"Comparison"}%-18s ${"Measure"}%-8s ${"Days"}%5s ${"Edge/day"}%10s ${"DM stat"}%8s ${"p-value"}%8s  Verdict"
      val rows = cs.map { c =>
        val unit = if c.measure == Measure.Profit then "€" else "€/MWh"
        f"  ${c.zone.code}%-6s ${s"${c.better} vs ${c.than}"}%-18s ${c.measure}%-8s ${c.days}%5d ${f"${c.meanEdge}%+.1f $unit"}%10s ${c.stat}%8.2f ${c.pValue}%8.3f  ${verdict(c)}"
      }
      ("Is the difference real? Diebold-Mariano test on the daily results (p < 0.05 = real, not luck):" :: head :: rows).mkString("\n") +
        "\n  Edge/day > 0 means the first method did better: more € of battery profit, or a smaller price error."

  // Which comparisons the daily report shows (the backtest report always shows all of them)
  def inDailyReport(better: Method, than: Method): Boolean =
    // TODO(human)
    true

  // The daily report's short version: one line per comparison, profit and error side by side
  def brief(cs: List[Comparison]): String =
    if cs.isEmpty then "Is the difference real? Not enough days to test."
    else
      def cell(c: Comparison) =
        val unit = if c.measure == Measure.Profit then "€/day" else "€/MWh"
        val who = if !c.significant then "luck?" else if c.meanEdge > 0 then c.better.label else c.than.label
        f"${c.measure}%-6s ${f"${c.meanEdge}%+.1f $unit"}%12s p ${c.pValue}%.2f ${who}%-8s"
      val rows = cs.filter(c => inDailyReport(c.better, c.than))
        .groupBy(c => (c.zone, c.better, c.than)).toList
        .sortBy((k, _) => cs.indexWhere(c => (c.zone, c.better, c.than) == k))
        .map { case ((zone, a, b), pair) =>
          (f"  ${zone.code}%-6s ${s"$a vs $b"}%-18s " + pair.map(cell).mkString("   ")).stripTrailing
        }
      ("Is the difference real? Diebold-Mariano test (p < 0.05 = real; the name says who really is better):" :: rows)
        .mkString("\n") + "\n  Edge > 0 = the first method did better: more € of profit, or a smaller price error."

  // ---- Student's t distribution (needed for the p-value) ----

  // P(T <= t) for Student's t with v degrees of freedom
  def studentT(t: Double, v: Double): Double =
    val tail = 0.5 * incompleteBeta(v / 2, 0.5, v / (v + t * t))
    if t >= 0 then 1 - tail else tail

  // log Gamma function (Lanczos approximation, accurate to ~1e-10)
  def lnGamma(x: Double): Double =
    val cof = Array(76.18009172947146, -86.50532032941677, 24.01409824083091,
      -1.231739572450155, 0.1208650973866179e-2, -0.5395239384953e-5)
    val tmp = x + 5.5 - (x + 0.5) * math.log(x + 5.5)
    val ser = cof.zipWithIndex.foldLeft(1.000000000190015)((s, ci) => s + ci._1 / (x + 1 + ci._2))
    -tmp + math.log(2.5066282746310005 * ser / x)

  // Regularized incomplete beta function I_x(a, b) (continued fraction, Numerical Recipes)
  def incompleteBeta(a: Double, b: Double, x: Double): Double =
    if x <= 0 then 0.0
    else if x >= 1 then 1.0
    else
      val front = math.exp(lnGamma(a + b) - lnGamma(a) - lnGamma(b) + a * math.log(x) + b * math.log(1 - x))
      if x < (a + 1) / (a + b + 2) then front * betaFraction(a, b, x) / a
      else 1 - front * betaFraction(b, a, 1 - x) / b

  private def betaFraction(a: Double, b: Double, x: Double): Double =
    val tiny = 1e-300
    def fix(v: Double) = if math.abs(v) < tiny then tiny else v
    var c = 1.0
    var d = 1 / fix(1 - (a + b) * x / (a + 1))
    var h = d
    var m = 1
    var done = false
    while !done && m <= 300 do
      val m2 = 2 * m
      val even = m * (b - m) * x / ((a - 1 + m2) * (a + m2))
      d = 1 / fix(1 + even * d); c = fix(1 + even / c); h *= d * c
      val odd = -(a + m) * (a + b + m) * x / ((a + m2) * (a + 1 + m2))
      d = 1 / fix(1 + odd * d); c = fix(1 + odd / c)
      val step = d * c
      h *= step
      done = math.abs(step - 1) < 3e-14
      m += 1
    h
