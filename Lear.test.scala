package power

import java.time.{Instant, LocalDate}

class LassoTest extends munit.FunSuite:

  // y = 3·x0 - 2·x2 + noise; x1, x3, x4 are irrelevant
  val rnd = new scala.util.Random(7)
  val x = Array.fill(300)(Array.fill(5)(rnd.nextGaussian()))
  val y = x.map(r => 3 * r(0) - 2 * r(2) + 0.1 * rnd.nextGaussian())

  test("soft threshold shrinks towards zero and clips") {
    assertEquals(Lasso.softThreshold(5, 2), 3.0)
    assertEquals(Lasso.softThreshold(-5, 2), -3.0)
    assertEquals(Lasso.softThreshold(1, 2), 0.0)
  }

  test("the path starts empty and ends near least squares") {
    val p = Lasso.path(x, y)
    assert(p.head._2.forall(_ == 0.0))
    val last = p.last._2
    assertEqualsDouble(last(0), 3.0, 0.05)
    assertEqualsDouble(last(2), -2.0, 0.05)
  }

  test("AIC keeps the real inputs and drops (almost all) noise") {
    val b = Lasso.bestByAic(x, y)
    assertEqualsDouble(b(0), 3.0, 0.1)
    assertEqualsDouble(b(2), -2.0, 0.1)
    assert(List(1, 3, 4).map(i => math.abs(b(i))).sum < 0.1)
  }

class LearTest extends munit.FunSuite:
  import Lear.*

  test("the price transform undoes itself, and tames spikes") {
    val s = Squash.of(Seq(50.0, 60, 70, 80, 90))
    List(-500.0, 0, 65, 3000).foreach(v => assertEqualsDouble(s.undo(s(v)), v, 1e-6))
    assert(s(3000) < 10) // a 3000 € spike becomes a single-digit number
  }

  test("smoothing: a moving average of neighbours on the same day, nothing else") {
    val t0 = Instant.parse("2026-11-20T23:00:00Z")
    val ps = List(10.0, 40, 10, 40, 10).zipWithIndex.map((v, i) => PricePoint(t0.plusSeconds(900L * i), v))
    assertEquals(smooth(ps, Smooth.None), ps)
    assertEquals(smooth(ps, Smooth.Moving(3)).map(_.eurPerMwh), List(25.0, 20, 30, 20, 25))
    assertEquals(smooth(ps, Smooth.Moving(3)).map(_.time), ps.map(_.time))
    assertEquals(smooth(ps, Smooth.Hourly).map(_.eurPerMwh).take(4), List.fill(4)(25.0))
    assertEquals(Smoothing, Smooth.Moving(9)) // the choice made on validation days
  }

  test("quarter of the day follows the local clock") {
    assertEquals(quarter(Instant.parse("2026-11-20T23:00:00Z")), 0)   // 00:00 Prague
    assertEquals(quarter(Instant.parse("2026-11-20T07:45:00Z")), 35)  // 08:45 Prague
  }

  // A synthetic zone: price = 40 + 0.01·residual + a daily shape, with residual from "weather"
  val start = LocalDate.parse("2026-01-01")
  val days = (0 until 120).map(start.plusDays(_))
  def residual(t: Instant) = 5000 + 2000 * math.sin(t.getEpochSecond / 86400.0 * 1.7) + 500 * math.cos(t.getEpochSecond / 3600.0)
  def priceOf(t: Instant) = 40 + 0.01 * residual(t) + 10 * math.sin(quarter(t) / 96.0 * 2 * math.Pi)
  val slots = days.flatMap(Forecast.slotsOf).map { t =>
    Slot(t, Some(priceOf(t)), Some(residual(t) + 1000), Some(residual(t)), Some(600.0), Some(400.0), Some(0.0))
  }.toList
  val history = Zone.values.map(z => z -> slots).toMap

  test("fits a known relation and forecasts it out of sample") {
    val target = days.last
    val actual = actualExo(history)
    val model = Model(Zone.CZ, history, actual)
    val exoTomorrow = actual(Zone.CZ).filter((h, _) => Fundamentals.day(h) == target)
    val f = model.forecast(target, exoTomorrow)
    assert(f.isRight, f.toString)
    val err = Fundamentals.mean(f.toOption.get.map(p => math.abs(p.eurPerMwh - priceOf(p.time))))
    assert(err < 2.0, s"average error $err €/MWh")
  }

  test("no lookahead: changing the target day's prices does not change its forecast") {
    val target = days.last
    val actual = actualExo(history)
    val exoTomorrow = actual(Zone.CZ).filter((h, _) => Fundamentals.day(h) == target)
    val f1 = Model(Zone.CZ, history, actual).forecast(target, exoTomorrow)
    val spiked = history.updated(Zone.CZ, slots.map(s => if Fundamentals.day(s.time) == target then s.copy(price = Some(9999.0)) else s))
    val f2 = Model(Zone.CZ, spiked, actualExo(spiked)).forecast(target, exoTomorrow)
    assertEquals(f1, f2)
  }

  test("too little history: a clear reason instead of a forecast") {
    val short = Zone.values.map(z => z -> slots.filter(s => Fundamentals.day(s.time).isAfter(days(100)))).toMap
    val actual = actualExo(short)
    val f = Model(Zone.CZ, short, actual).forecast(days.last, actual(Zone.CZ))
    assert(f.left.exists(_.contains("not enough history")), f.toString)
  }
