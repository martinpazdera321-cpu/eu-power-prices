package power

import java.time.{Instant, LocalDate}

class ProfitMixTest extends munit.FunSuite:
  import ProfitMix.*

  test("the grid holds every 10% split over the three inputs, each adding up to 100%") {
    assertEquals(Grid.size, 66) // (10 + 2 choose 2)
    assert(Grid.forall(w => math.abs(w.values.sum - 1) < 1e-9))
    assert(Grid.contains(Map(Forecast.Naive -> 0.0, Forecast.FromWeather -> 0.0, Lear.Name -> 1.0)))
  }

  test("blend is the weighted average slot by slot, and needs every input") {
    val t = Instant.parse("2026-12-07T00:00:00Z")
    def f(x: Double) = List(PricePoint(t, x))
    val all = Map(Forecast.Naive -> f(100), Forecast.FromWeather -> f(200), Lear.Name -> f(400))
    val w = Map(Forecast.Naive -> 0.5, Forecast.FromWeather -> 0.0, Lear.Name -> 0.5)
    assertEquals(blend(all, w).map(_.map(_.eurPerMwh)), Some(List(250.0)))
    assertEquals(blend(all - Lear.Name, w), None)
  }

  test("the weights that earned most on the earlier days win; too few days means equal weights") {
    val days = (1 to 5).toList.map(LocalDate.of(2026, 11, _))
    val winner = 7
    val earned = (for d <- days; i <- Grid.indices yield (d, i) -> (if i == winner then 10.0 else 1.0)).toMap
    assertEquals(bestWeights(earned, days), Grid(winner))
    assertEquals(bestWeights(earned, days.take(Combine.MinDays - 1)), Equal)
  }

class ShapeMixTest extends munit.FunSuite:
  import ShapeMix.*
  val t0 = Instant.parse("2026-12-07T00:00:00Z")
  def series(xs: Double*) = xs.toList.zipWithIndex.map((x, i) => PricePoint(t0.plusSeconds(900L * i), x))
  def real(xs: Double*) = series(xs*).map(p => p.time -> p.eurPerMwh).toMap

  test("a forecast that is only shifted up or down has no shape error") {
    assertEqualsDouble(shapeError(series(150, 250, 350), real(100, 200, 300)).get, 0.0, 1e-9)
  }

  test("a forecast with the hours in the wrong order has a shape error") {
    // means are both 200; deviations (+100, 0, -100) vs (-100, 0, +100)
    assertEqualsDouble(shapeError(series(300, 200, 100), real(100, 200, 300)).get, 400.0 / 3, 1e-9)
  }

  test("weights follow 1 / shape error squared; too few days means equal weights") {
    val days = (1 to 3).toList.map(LocalDate.of(2026, 11, _))
    val errs = Map(Forecast.Naive -> 20.0, Forecast.FromWeather -> 10.0, Lear.Name -> 10.0)
    val errors = for d <- days; (m, e) <- errs yield (m, d) -> e
    val w = weights(errors.toMap, days)
    assertEqualsDouble(w(Forecast.FromWeather) / w(Forecast.Naive), 4.0, 1e-9)
    assertEqualsDouble(weights(errors.toMap, days.take(2))(Lear.Name), 1.0 / 3, 1e-9)
  }
