package power

import java.time.Instant

class AnalysisTest extends munit.FunSuite:

  val t0 = Instant.parse("2026-12-04T00:00:00Z")

  // Hourly prices starting at t0
  def hourly(prices: Double*): List[PricePoint] =
    prices.toList.zipWithIndex.map((p, i) => PricePoint(t0.plusSeconds(i * 3600L), p))

  test("average of prices") {
    assertEqualsDouble(Analysis.average(hourly(10, 20, 30)), 20.0, 1e-9)
  }

  test("average of empty list is 0") {
    assertEqualsDouble(Analysis.average(Nil), 0.0, 1e-9)
  }

  test("cheapest 2h window is found") {
    val w = Analysis.cheapestWindow(hourly(50, 10, 20, 30, 90), hours = 2).get
    assertEquals(w.start, t0.plusSeconds(3600))
    assertEquals(w.end, t0.plusSeconds(3 * 3600))
    assertEqualsDouble(w.avgPrice, 15.0, 1e-9)
  }

  test("negative prices are counted") {
    assertEquals(Analysis.summarize(hourly(-5, 10, -1, 3)).negativeCount, 2)
  }

  test("empty API data becomes NoData, not a crash") {
    val json = """{"unix_seconds":[],"price":[]}"""
    assertEquals(Api.parse(Zone.CZ, json), Left(FetchError.NoData(Zone.CZ)))
  }

  test("broken JSON becomes BadJson, not a crash") {
    assert(Api.parse(Zone.CZ, "not json").isLeft)
  }

  test("rate limit and server errors are retried, bad data is not") {
    assert(Api.isRetryable(FetchError.Http(Zone.CZ, 429)))
    assert(Api.isRetryable(FetchError.Http(Zone.CZ, 503)))
    assert(!Api.isRetryable(FetchError.Http(Zone.CZ, 404)))
    assert(!Api.isRetryable(FetchError.NoData(Zone.CZ)))
  }
