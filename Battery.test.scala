package power

import java.time.Instant

class BatteryTest extends munit.FunSuite:

  val t0 = Instant.parse("2026-12-04T00:00:00Z")

  def hourly(prices: Double*): List[PricePoint] =
    prices.toList.zipWithIndex.map((p, i) => PricePoint(t0.plusSeconds(i * 3600L), p))

  // 1 MWh battery, charges fully in 1 hour, no losses
  val perfect = Battery(capacityMwh = 1.0, powerMw = 1.0, roundTripEfficiency = 1.0)

  test("buys low, sells high") {
    val plan = BatteryOptimizer.optimize(hourly(10, 10, 100, 100), perfect).get
    assertEqualsDouble(plan.profitEur, 90.0, 1e-9)
  }

  test("efficiency losses reduce profit") {
    val lossy = perfect.copy(roundTripEfficiency = 0.81) // 90% each way
    val plan = BatteryOptimizer.optimize(hourly(10, 100), lossy).get
    assertEqualsDouble(plan.profitEur, 100 * 0.9 - 10 / 0.9, 1e-9)
  }

  test("flat prices with losses: battery stays idle") {
    val lossy = perfect.copy(roundTripEfficiency = 0.9)
    val plan = BatteryOptimizer.optimize(hourly(50, 50, 50, 50), lossy).get
    assertEqualsDouble(plan.profitEur, 0.0, 1e-9)
    assertEquals(plan.blocks, Nil)
  }

  test("negative price: battery gets paid to charge") {
    val plan = BatteryOptimizer.optimize(hourly(-20, 30), perfect).get
    assertEqualsDouble(plan.profitEur, 50.0, 1e-9)
  }

  test("slower battery spreads charging over several slots") {
    val slow = perfect.copy(powerMw = 0.5) // needs 2 hours to fill
    val plan = BatteryOptimizer.optimize(hourly(10, 10, 100, 100), slow).get
    assertEqualsDouble(plan.profitEur, 90.0, 1e-9)
    assertEquals(plan.blocks.map(_.action), List(Action.Charge, Action.Discharge))
    assertEquals(plan.blocks.head.end, t0.plusSeconds(2 * 3600))
  }

  test("wear cost stops trades on small price differences") {
    val worn = perfect.copy(degradationEurPerMwh = 20.0)
    val plan = BatteryOptimizer.optimize(hourly(10, 25), worn).get
    assertEqualsDouble(plan.profitEur, 0.0, 1e-9)
    assertEquals(plan.blocks, Nil)
  }
