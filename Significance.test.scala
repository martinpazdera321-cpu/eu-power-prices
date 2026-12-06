package power

import java.time.{Instant, LocalDate}

class SignificanceTest extends munit.FunSuite:
  import Significance.*

  test("Student's t distribution matches the tables") {
    assertEqualsDouble(studentT(0, 10), 0.5, 1e-12)
    assertEqualsDouble(studentT(2.0, 10), 0.963306, 1e-5)
    assertEqualsDouble(studentT(2.228139, 10), 0.975, 1e-5)   // the 5% two-sided critical value
    assertEqualsDouble(studentT(-1.5, 4), 1 - studentT(1.5, 4), 1e-12)
    assertEqualsDouble(studentT(1.959964, 1e7), 0.975, 1e-4)   // many days: the normal distribution
  }

  test("long-run variance without lags is the plain variance") {
    val xs = Seq(1.0, 3.0, 2.0, 6.0)
    val m = xs.sum / 4
    assertEqualsDouble(longRunVariance(xs, 0), xs.map(x => (x - m) * (x - m)).sum / 4, 1e-12)
  }

  test("streaky days make the variance bigger") {
    val streaky = Seq.fill(10)(1.0) ++ Seq.fill(10)(-1.0)
    assert(longRunVariance(streaky, 3) > longRunVariance(streaky, 0))
  }

  test("a steady edge is significant, noise around zero is not") {
    val steady = (0 until 30).map(i => 10.0 + (i % 5 - 2))      // always about +10
    val noise = (0 until 30).map(i => if i % 2 == 0 then 8.0 else -8.0)
    assert(dieboldMariano(steady).get._2 < 0.001)
    assert(dieboldMariano(noise).get._2 > 0.5)
    assertEquals(dieboldMariano(Seq(1.0, 2.0)), None)          // too few days
    assertEquals(dieboldMariano(Seq.fill(10)(3.0)), None)       // no variation: nothing to test
  }

  val d0 = LocalDate.parse("2026-11-01")
  def score(m: Method, i: Int, earned: Double, error: Double) = DayScore(Zone.CZ, m, d0.plusDays(i), error, earned, 100)

  test("compare pairs days and gives the edge the right sign") {
    val scores = (0 until 20).toList.flatMap(i => List(
      score(Forecast.FromWeather, i, 60 + (i % 3), 20),
      score(Forecast.Naive, i, 50, 30 + (i % 4))
    )) :+ score(Forecast.Naive, 25, 0, 0) // a day only naive has: ignored
    val profit = compare(scores, Zone.CZ, Forecast.FromWeather, Forecast.Naive, Measure.Profit).get
    val error = compare(scores, Zone.CZ, Forecast.FromWeather, Forecast.Naive, Measure.Error).get
    assertEquals(profit.days, 20)
    assert(profit.meanEdge > 0 && profit.significant)
    assert(error.meanEdge > 0 && error.significant) // weather's error is smaller: positive edge
  }

class CombineTest extends munit.FunSuite:

  val d = LocalDate.parse("2026-11-20")
  val Two = List(Forecast.Naive, Forecast.FromWeather)
  def score(m: Method, daysBefore: Int, error: Double) = DayScore(Zone.CZ, m, d.minusDays(daysBefore), error, 0, 0)

  test("weights: twice as accurate counts four times as much") {
    val scores = (1 to 5).toList.flatMap(i => List(score(Forecast.Naive, i, 20), score(Forecast.FromWeather, i, 10)))
    val w = Combine.weights(scores, Zone.CZ, d, Two)
    assertEqualsDouble(w(Forecast.FromWeather), 0.8, 1e-9)
    assertEqualsDouble(w(Forecast.Naive), 0.2, 1e-9)
  }

  test("weights never look at the day being forecast or later") {
    val past = (1 to 5).toList.flatMap(i => List(score(Forecast.Naive, i, 20), score(Forecast.FromWeather, i, 20)))
    val future = List(score(Forecast.Naive, 0, 1000), score(Forecast.Naive, -3, 1000))
    assertEquals(Combine.weights(past ++ future, Zone.CZ, d, Two), Combine.weights(past, Zone.CZ, d, Two))
  }

  test("too little track record: equal weights") {
    val w = Combine.weights(List(score(Forecast.Naive, 1, 5)), Zone.CZ, d)
    assertEquals(w, Combine.Inputs.map(_ -> 1.0 / 3).toMap)
    assertEquals(Combine.Inputs, List(Forecast.Naive, Forecast.FromWeather, Lear.Name))
  }

  val t = Instant.parse("2026-11-20T00:00:00Z")
  def f(p: Double) = List(PricePoint(t, p), PricePoint(t.plusSeconds(900), p * 2))

  test("mix is the weighted average, slot by slot") {
    val m = Combine.mix(Map(Forecast.Naive -> f(100), Forecast.FromWeather -> f(200)), Map(Forecast.Naive -> 0.25, Forecast.FromWeather -> 0.75))
    assertEquals(m.map(_.map(_.eurPerMwh)), Right(List(175.0, 350.0)))
  }

  test("mix needs two forecasts") {
    assert(Combine.mix(Map(Forecast.Naive -> f(100)), Map(Forecast.Naive -> 0.5, Forecast.FromWeather -> 0.5)).isLeft)
  }

class ChooseTest extends munit.FunSuite:

  val d0 = LocalDate.parse("2026-11-01")
  def day(m: Method, i: Int, earned: Double) = DayScore(Zone.CZ, m, d0.plusDays(i), 10, earned, 100)

  test("the battery stays on the mix when a rival is only luckily ahead") {
    // lear ahead on average, but by noise: +1 € on average with ±30 € swings
    val scores = (0 until 30).toList.flatMap(i => List(day(Combine.Mix, i, 50), day(Lear.Name, i, 51 + (if i % 2 == 0 then 30 else -30))))
    assertEquals(Pipeline.choose(scores, Zone.CZ).map(_.method), Some(Combine.Mix))
    assertEquals(Pipeline.rank(scores)(Zone.CZ).head._1, Lear.Name) // the old rule would have switched
  }

  test("the battery switches when a rival beats the mix for real") {
    val scores = (0 until 30).toList.flatMap(i => List(day(Combine.Mix, i, 50), day(Lear.Name, i, 60 + (i % 3))))
    val chosen = Pipeline.choose(scores, Zone.CZ)
    assertEquals(chosen.map(_.method), Some(Lear.Name))
    assert(chosen.exists(_.reason.contains("for real")))
  }

  test("no mix scores: no choice, the ranking decides") {
    assertEquals(Pipeline.choose(List(day(Lear.Name, 0, 5)), Zone.CZ), None)
  }

  test("rules are judged walk-forward: day d only sees days before it") {
    val scores = (0 until 40).toList.flatMap(i => List(day(Combine.Mix, i, 50), day(Lear.Name, i, if i < 35 then 40 else 90)))
    val r = Pipeline.judgeRules(scores).filter(_.zone == Zone.CZ)
    // lear only jumps ahead on days 35-39: no rule could have known, both stay on the mix there
    r.foreach(x => (35 until 40).foreach(i => assertEquals(x.earned(d0.plusDays(i)), 50.0)))
    assert(r.forall(_.earned.size == 30)) // days 10..39 have 10+ days of history
  }
