package power

import java.time.{Instant, LocalDate, YearMonth}
import java.time.temporal.ChronoUnit.HOURS

class WeatherTest extends munit.FunSuite:

  test("regression recovers known weights") {
    val x = (0 until 200).toVector.map(i => Array(1.0, i.toDouble, (i % 7).toDouble))
    val y = x.map(r => 5 + 2 * r(1) - 3 * r(2))
    val b = Regression.fit(x, y, lambda = 0).get
    assertEqualsDouble(b(0), 5.0, 1e-6)
    assertEqualsDouble(b(1), 2.0, 1e-6)
    assertEqualsDouble(b(2), -3.0, 1e-6)
  }

  test("regression gives up on no data") {
    assertEquals(Regression.fit(Vector.empty, Vector.empty), None)
  }

  test("Open-Meteo JSON: several places, day-before columns, gaps dropped") {
    val names = Weather.points(Zone.CZ)
    def loc(temp: String) =
      s"""{"hourly":{"time":["2026-12-01T00:00","2026-12-01T01:00"],
         |"temperature_2m_previous_day1":[$temp,1.5],"wind_speed_100m_previous_day1":[5.0,6.0],
         |"shortwave_radiation_previous_day1":[0,0]}}""".stripMargin
    val json = "[" + (loc("null") :: List.fill(names.size - 1)(loc("2.0"))).mkString(",") + "]"
    val rows = Weather.parse(Zone.CZ, json, "_previous_day1").toOption.get
    assertEquals(rows.size, names.size * 2 - 1) // first place's first hour has no temperature
    assertEquals(rows.head.time, Instant.parse("2026-12-01T01:00:00Z"))
  }

  test("Open-Meteo JSON with the wrong number of places is rejected") {
    assert(Weather.parse(Zone.CZ, """{"hourly":{"time":[]}}""", "").isLeft)
  }

  test("weather CSV round trip and merge") {
    val t = Instant.parse("2026-12-01T00:00:00Z")
    val a = WeatherRow(t, "CZ-prague", 1.5, 6.25, 0.0)
    val b = a.copy(windMs = 9.0)
    assertEquals(WeatherStore.fromCsv(WeatherStore.toCsv(List(a))), Right(List(a)))
    assertEquals(WeatherStore.merge(List(a), List(b)), List(b))
  }

  test("wind terms: cut off above 25 m/s, average the powers") {
    val terms = WeatherModel.windTerms(Seq(10.0, 30.0))
    assertEqualsDouble(terms(0), (1.0 + 2.5) / 2, 1e-9)
    assertEqualsDouble(terms(2), (1.0 + 15.625) / 2, 1e-9)
  }

  test("an hour only counts when every place has weather") {
    val t = Instant.parse("2026-12-01T00:00:00Z")
    val pts = Weather.points(Zone.CZ)
    val all = pts.map(p => WeatherRow(t, p.name, 0, 5, 0))
    assertEquals(WeatherModel.conditions(Zone.CZ, all).size, 1)
    assertEquals(WeatherModel.conditions(Zone.CZ, all.tail).size, 0)
  }

  // 50 days where Czech wind power = 100 x speed (m/s), solar = 2 x radiation, load = 8000 - 50 x temperature
  val start = LocalDate.parse("2026-10-01")
  val days = (0 until 50).map(start.plusDays(_))
  val hours: Vector[Instant] = days.flatMap(d => Forecast.slotsOf(d).map(_.truncatedTo(HOURS)).distinct).toVector
  def speed(i: Int) = 2.0 + (i * 37 % 11)
  def temp(i: Int) = -5.0 + (i * 13 % 20)
  def sun(h: Instant) = { val hr = h.atZone(Fundamentals.Market).getHour; if hr >= 8 && hr <= 15 then 300.0 else 0.0 }
  val weatherRows = hours.zipWithIndex.flatMap((h, i) => Weather.points(Zone.CZ).map(p => WeatherRow(h, p.name, temp(i), speed(i), sun(h)))).toList
  val slots = hours.zipWithIndex.flatMap { (h, i) =>
    (0 until 4).map(q => Slot(h.plusSeconds(q * 900L), Some(100.0), Some(8000 - 50 * temp(i)), None, Some(2 * sun(h)), Some(100 * speed(i)), Some(0.0)))
  }.toList

  test("weather model learns wind, solar and load from history and predicts an unseen day") {
    val model = WeatherModel(Zone.CZ, slots, weatherRows)
    val target = days.last
    val pairs = model.check(target, trainDays = 30)
    assertEquals(pairs.size, 24)
    pairs.foreach { (p, a) =>
      assertEqualsDouble(p.windOnshore, a.windOnshore, 30.0)
      assertEqualsDouble(p.solar, a.solar, 5.0)
      assertEqualsDouble(p.load, a.load, 30.0)
    }
    assertEquals(model.residualLoad(target, 30).map(_.size), Right(96))
  }

  test("weather model refuses a day without a weather forecast") {
    val model = WeatherModel(Zone.CZ, slots, weatherRows)
    assert(model.predict(days.last.plusDays(1), 30).isLeft)
  }

  test("gas JSON: monthly values, missing months skipped") {
    val json = """{"observations":[{"date":"2026-09-01","value":"25.494"},{"date":"2026-10-01","value":"."}]}"""
    assertEquals(MarketSignals.parseGas(json), Right(List(GasPrice(YearMonth.of(2026, 9), 25.494))))
  }

  test("installed capacity JSON") {
    val json = """{"time":["11.2026","12.2026"],"production_types":[{"name":"Wind onshore","data":[72.1,null]}]}"""
    assertEquals(MarketSignals.parseCapacity(json), Right(List(Capacity(YearMonth.of(2026, 11), "Wind onshore", 72.1))))
  }

class RiskTest extends munit.FunSuite:

  val d0 = LocalDate.parse("2026-01-01")
  def series(xs: Double*) = xs.zipWithIndex.map((x, i) => d0.plusDays(i) -> x)

  test("sample standard deviation, like pandas") {
    assertEqualsDouble(Risk.stdev(Seq(2.0, 4.0, 4.0, 4.0, 5.0, 5.0, 7.0, 9.0)), 2.138089935, 1e-6)
  }

  test("drawdown: worst fall of the running sum from its peak") {
    assertEqualsDouble(Risk.maxDrawdown(Seq(10, 5, -8, -4, 20)), -12.0, 1e-9)
    assertEqualsDouble(Risk.maxDrawdown(Seq(1, 2, 3)), 0.0, 1e-9)
    assertEqualsDouble(Risk.maxDrawdown(Seq(-5, 1)), -5.0, 1e-9) // losing from day one counts
  }

  test("profit adds up, it does not compound") {
    val r = Risk.stats(Zone.CZ, Method.Naive, series(10, 10, 10)).get
    assertEqualsDouble(r.totalEur, 30.0, 1e-9)
    assertEqualsDouble(r.perYearEur, 3650.0, 1e-9)
    assertEquals(r.sharpe, None) // no volatility: Sharpe undefined
  }

  test("Sharpe, losing days and worst day") {
    val r = Risk.stats(Zone.CZ, Method.Naive, series(10, -2, 6)).get
    assertEquals(r.losingDays, 1)
    assertEqualsDouble(r.worstDayEur, -2.0, 1e-9)
    assertEqualsDouble(r.sharpe.get, (14.0 / 3 * 365) / (Risk.stdev(Seq(10, -2, 6)) * math.sqrt(365)), 1e-9)
  }
