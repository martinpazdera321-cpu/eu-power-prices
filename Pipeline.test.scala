package power

import java.time.{Instant, LocalDate, LocalTime}
import scala.concurrent.duration.*

class PipelineTest extends munit.FunSuite:

  val d = LocalDate.parse("2026-12-06")
  val battery = Battery(capacityMwh = 1.0, powerMw = 0.5, roundTripEfficiency = 0.9, degradationEurPerMwh = 20.0)

  // A day of prices with a cheap night and an expensive evening
  def dayPrices(day: LocalDate, shift: Double = 0): List[PricePoint] =
    Forecast.slotsOf(day).zipWithIndex.map((t, i) => PricePoint(t, (if i < 32 then 50.0 else if i > 64 then 250.0 else 120.0) + shift))

  test("a market day has 96 slots, 92 or 100 when the clocks change") {
    assertEquals(Forecast.slotsOf(d).size, 96)
    assertEquals(Forecast.slotsOf(LocalDate.parse("2026-03-29")).size, 92)
    assertEquals(Forecast.slotsOf(LocalDate.parse("2026-10-25")).size, 100)
    assertEquals(Forecast.slotsOf(d).head, Instant.parse("2026-12-05T23:00:00Z")) // midnight in Prague
  }

  test("naive forecast repeats yesterday's prices at the same clock time") {
    val yesterday = dayPrices(d.minusDays(1))
    val history = Map(Zone.CZ -> yesterday.map(p => Slot(p.time, Some(p.eurPerMwh), None, None, None, None, None)))
    val f = Forecast.naive(Zone.CZ, d, history).toOption.get
    assertEquals(f.map(_.eurPerMwh), yesterday.map(_.eurPerMwh))
    assertEquals(f.head.time, Forecast.slotsOf(d).head)
    assert(Forecast.naive(Zone.CZ, d.plusDays(1), history).isLeft) // today's prices missing -> no guess
  }

  test("forecast JSON: null values are left out, not turned into zero") {
    val json = """{"unix_seconds":[1796425200,1796426100],"forecast_values":[1500.5,null]}"""
    assertEquals(Forecast.parseForecast(Zone.DE, json), Right(Map(Instant.ofEpochSecond(1796425200) -> 1500.5)))
  }

  test("regional residual load forecast needs every country") {
    val t = Instant.parse("2026-12-06T00:00:00Z")
    val all = Zone.values.map(z => z -> Map(t -> 10.0)).toMap
    assertEquals(Forecast.driverLoad(Zone.CZ, Driver.Regional, all), Right(Map(t -> 40.0)))
    assert(Forecast.driverLoad(Zone.CZ, Driver.Regional, all - Zone.DE).isLeft)
    assertEquals(Forecast.driverLoad(Zone.PL, Driver.Own, all - Zone.DE), Right(Map(t -> 10.0)))
  }

  test("a plan valued at its own prices earns exactly what the optimizer promised") {
    val prices = dayPrices(d)
    val plan = BatteryOptimizer.optimize(prices, battery).get
    assertEqualsDouble(BatteryOptimizer.valueAt(plan.schedule.map(_._2), prices, battery), plan.profitEur, 1e-9)
  }

  test("perfect forecast captures 100%, a shifted one the same (shape matters, not level)") {
    val real = dayPrices(d)
    val actual = real.map(p => p.time -> p.eurPerMwh).toMap
    val exact = TrackRecord.scoreDay(Zone.CZ, Method.Naive, d, real, actual, battery).get
    assertEqualsDouble(exact.earned, exact.possible, 1e-9)
    assertEqualsDouble(exact.avgError, 0.0, 1e-9)
    val shifted = TrackRecord.scoreDay(Zone.CZ, Method.Naive, d, dayPrices(d, shift = 100), actual, battery).get
    assertEqualsDouble(shifted.avgError, 100.0, 1e-9)
    assertEqualsDouble(shifted.earned, exact.possible, 1e-9)
  }

  test("a forecast with the wrong shape loses money at real prices") {
    // Reality: expensive morning, cheap evening. Forecast: the opposite.
    // The plan buys when it's really expensive and sells when it's really cheap.
    val slots = Forecast.slotsOf(d)
    val real = slots.zipWithIndex.map((t, i) => PricePoint(t, if i < 48 then 250.0 else 50.0))
    val wrong = slots.zipWithIndex.map((t, i) => PricePoint(t, if i < 48 then 50.0 else 250.0))
    val score = TrackRecord.scoreDay(Zone.CZ, Method.Naive, d, wrong, real.map(p => p.time -> p.eurPerMwh).toMap, battery).get
    assert(score.earned < 0, score.toString)
  }

  test("no score until every real price of the day is known") {
    val real = dayPrices(d)
    val partial = real.take(50).map(p => p.time -> p.eurPerMwh).toMap
    assertEquals(TrackRecord.scoreDay(Zone.CZ, Method.Naive, d, real, partial, battery), None)
  }

  test("auction deadline is 12:00 Prague time the day before") {
    assertEquals(TrackRecord.gateClosure(d), Instant.parse("2026-12-05T11:00:00Z"))
  }

  test("forecast log: CSV round trip, newer forecast for the same slot wins") {
    val t = Instant.parse("2026-12-06T00:00:00Z")
    val old = Logged(Instant.parse("2026-12-05T08:00:00Z"), Zone.CZ, Method.Naive, t, 100.0)
    val newer = old.copy(madeAt = Instant.parse("2026-12-05T10:00:00Z"), price = 110.5)
    val other = old.copy(method = Method.FromWeather)
    val merged = TrackRecord.merge(List(old, other), List(newer))
    assertEquals(merged.size, 2)
    assertEquals(merged.find(_.method == Method.Naive).get.price, 110.5)
    assertEquals(TrackRecord.fromCsv(TrackRecord.toCsv(merged)), Right(merged))
  }

  test("track record: logged days are scored and added up per zone and method") {
    val real = dayPrices(d)
    val history = Map(Zone.CZ -> real.map(p => Slot(p.time, Some(p.eurPerMwh), None, None, None, None, None)))
    val made = Instant.parse("2026-12-05T09:00:00Z")
    val log = real.map(p => Logged(made, Zone.CZ, Method.Naive, p.time, p.eurPerMwh + 10))
    val summary = TrackRecord.summarize(TrackRecord.scoreLog(log, history, battery))
    assertEquals(summary.map(s => (s.zone, s.method, s.days)), List((Zone.CZ, Method.Naive, 1)))
    assertEqualsDouble(summary.head.avgError, 10.0, 1e-9)
    assertEqualsDouble(summary.head.capture.get, 1.0, 1e-9)
  }

  test("daemon waits until the next run time, today or tomorrow") {
    val morning = Instant.parse("2026-12-05T08:00:00Z") // 09:00 in Prague
    assertEquals(Pipeline.untilNext(morning, LocalTime.of(10, 30)), 90.minutes)
    assertEquals(Pipeline.untilNext(morning, LocalTime.of(9, 0)), 24.hours)
  }

  test("plan display merges pieces of the same action into one window") {
    val t = Instant.parse("2026-12-06T00:00:00Z")
    def b(a: Action, from: Int, to: Int) = Block(a, t.plusSeconds(from * 900L), t.plusSeconds(to * 900L))
    val merged = Report.phases(List(b(Action.Charge, 0, 1), b(Action.Charge, 2, 4), b(Action.Discharge, 8, 10)))
    assertEquals(merged.map(p => (p._1, p._4)), List((Action.Charge, true), (Action.Discharge, false)))
    assertEquals(merged.head._3, t.plusSeconds(4 * 900L))
  }

  test("each zone plans on the method that earned most recently, if it's available today") {
    val p = Forecast.slotsOf(d).map(t => PricePoint(t, 1.0))
    val o = Outlook(Zone.AT, d, List(Method.Naive -> Right(p), Method.FromWeather -> Right(p), Method.Official -> Left("missing")), None, Nil,
      ranking = List(Method.Official -> 0.9, Method.Naive -> 0.63, Method.FromWeather -> 0.59))
    assertEquals(o.best.map(_._1), Some(Method.Naive))       // official ranked first but unavailable today
    assertEquals(o.copy(ranking = Nil).best.map(_._1), Some(Method.FromWeather)) // no ranking: fixed order
  }

  test("ranking leaves out the perfect-weather ceiling") {
    def sc(m: Method, earned: Double) = DayScore(Zone.CZ, m, d, 0, earned, 100)
    val r = Pipeline.rank(List(sc(Method.Naive, 60), sc(Method.FromWeather, 70), sc(Pipeline.PerfectWeather, 90)))
    assertEquals(r(Zone.CZ).map(_._1), List(Method.FromWeather, Method.Naive))
  }

  test("the live mix blends the same methods as the backtest, LEAR included") {
    // Two days of history: naive is available for tomorrow, the weather model is not (no driver)
    val history = Zone.values.toList.map { z =>
      z -> List(d.minusDays(1), d).flatMap(dayPrices(_)).map(p => Slot(p.time, Some(p.eurPerMwh), None, None, None, None, None))
    }.toMap
    val tomorrow = d.plusDays(1)
    val lear = dayPrices(tomorrow, shift = 100)
    val weights = Map(Forecast.Naive -> 0.5, Forecast.FromWeather -> 0.25, Lear.Name -> 0.25)
    val o = Pipeline.outlook(Zone.CZ, tomorrow, d, history, Map.empty, Map.empty, Main.settings.copy(battery = battery), weights, Right(lear))
    val live = o.forecasts.toMap.apply(Combine.Mix)
    val backtest = Combine.mix(Combine.inputsOf(o.forecasts), weights)
    assertEquals(live, backtest)
    // naive 2/3 + lear 1/3 (weather is missing, so the weights are rescaled): lear moves the mix up by 100/3
    val naive = o.forecasts.toMap.apply(Forecast.Naive).toOption.get
    assertEqualsDouble(live.toOption.get.head.eurPerMwh, naive.head.eurPerMwh + 100.0 / 3, 1e-9)
  }
