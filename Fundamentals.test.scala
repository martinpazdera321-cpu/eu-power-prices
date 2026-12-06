package power

import java.time.{Instant, LocalDate}

class FundamentalsTest extends munit.FunSuite:

  val curve = Curve(Vector(1000.0 -> 50.0, 2000.0 -> 100.0, 3000.0 -> 300.0))

  test("curve interpolates between knots and stays flat outside them") {
    assertEqualsDouble(curve.price(1500), 75.0, 1e-9)
    assertEqualsDouble(curve.price(2500), 200.0, 1e-9)
    assertEqualsDouble(curve.price(0), 50.0, 1e-9)
    assertEqualsDouble(curve.price(9000), 300.0, 1e-9)
  }

  test("fit recovers a linear merit order") {
    val points = (0 until 2000).map(i => (i * 10.0, i * 10.0 * 0.05)) // 0.05 EUR per MW
    val c = Fundamentals.fit(points).get
    assertEqualsDouble(c.price(10000), 500.0, 5.0)
  }

  test("fit never lets more residual load mean a lower price") {
    // Prices that fall at high load (noise) must not bend the curve down
    val points = (0 until 1000).map(i => (i.toDouble, if i < 800 then i.toDouble else 0.0))
    val prices = Fundamentals.fit(points).get.knots.map(_._2)
    assert(prices.zip(prices.tail).forall((a, b) => b >= a), prices.toString)
  }

  test("fit refuses to draw a curve from too few points") {
    assertEquals(Fundamentals.fit(Seq(1.0 -> 1.0, 2.0 -> 2.0)), None)
  }

  test("median of even and odd lists") {
    assertEqualsDouble(Fundamentals.median(Seq(3.0, 1.0, 2.0)), 2.0, 1e-9)
    assertEqualsDouble(Fundamentals.median(Seq(4.0, 1.0, 2.0, 3.0)), 2.5, 1e-9)
  }

  // 40 days of 15-minute slots where price = residual load / 100, with residual load
  // changing every slot in a pattern unrelated to "yesterday" or "last week"
  val start = Instant.parse("2025-12-31T23:00:00Z") // midnight 1 Jan 2026 in Prague
  val exact: Vector[Sample] = (0 until 40 * 96).toVector.map { i =>
    val mw = 5000.0 + (i * 7919 % 4000)
    Sample(start.plusSeconds(i * 900L), mw, mw / 100)
  }

  test("backtest: a model that matches the physics beats the naive guesses") {
    val score = Fundamentals.backtest(exact, trainDays = 20, testDays = 10).get
    assert(score.model < 2.0, score.toString)
    assert(score.model < score.yesterday && score.model < score.lastWeek, score.toString)
  }

  test("backtest only uses days before the test day") {
    // Prices jump on the last day: a curve trained on earlier days can't know that
    val jumped = exact.map(s => if Fundamentals.day(s.time) == LocalDate.parse("2026-02-09") then s.copy(price = s.price + 1000) else s)
    val score = Fundamentals.backtest(jumped, trainDays = 20, testDays = 1).get
    assert(score.model > 900, score.toString)
  }

  def slot(minutes: Int, price: Option[Double], residual: Option[Double]) =
    Slot(start.plusSeconds(minutes * 60L), price, None, residual, None, None, None)

  test("regional driver adds up all four zones and skips slots where one is missing") {
    val history = Map(
      Zone.CZ -> List(slot(0, Some(100.0), Some(1.0)), slot(15, Some(200.0), Some(1.0))),
      Zone.DE -> List(slot(0, None, Some(10.0)), slot(15, None, Some(10.0))),
      Zone.AT -> List(slot(0, None, Some(100.0)), slot(15, None, None)),
      Zone.PL -> List(slot(0, None, Some(1000.0)), slot(15, None, Some(1000.0)))
    )
    assertEquals(
      Fundamentals.samples(Zone.CZ, Driver.Regional, history),
      Vector(Sample(start, 1111.0, 100.0))
    )
    assertEquals(Fundamentals.samples(Zone.CZ, Driver.Own, history).size, 2)
  }

  test("hourly check averages the quarter-hours of each hour") {
    val day = Fundamentals.day(start)
    val s = Vector(Sample(start, 1000, 60), Sample(start.plusSeconds(900), 1000, 40))
    val hours = Fundamentals.check(s, day, curve)
    assertEquals(hours.size, 1)
    assertEqualsDouble(hours.head.actual, 50.0, 1e-9)
    assertEqualsDouble(hours.head.gap, 0.0, 1e-9)
  }
