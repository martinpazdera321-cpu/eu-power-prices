package power

import java.time.{Instant, LocalDate}

class DashboardTest extends munit.FunSuite:

  test("axis ticks are round numbers that cover the data") {
    val t = Charts.ticks(13, 487)
    assertEquals(t.head, 0.0)
    assert(t.last >= 487)
    assert(t.size >= 4 && t.size <= 8, t)
    assertEquals(Charts.ticks(5, 5).size > 1, true) // flat data still gets an axis
  }

  test("SVG numbers use a dot whatever the computer's language") {
    val old = java.util.Locale.getDefault
    try
      java.util.Locale.setDefault(java.util.Locale.GERMANY)
      assertEquals(Charts.num(1234.56), "1234.6")
    finally java.util.Locale.setDefault(old)
  }

  test("text is escaped") {
    assertEquals(Charts.esc("""a<b & "c">"""), "a&lt;b &amp; &quot;c&quot;&gt;")
  }

  test("a line chart breaks at gaps and carries its data for hover") {
    val c = Charts.LineChart("x", Vector("a", "b", "c", "d"), Vector(0, 3),
      List(Charts.Series("naive", 1, Vector(Some(1.0), None, Some(3.0), Some(4.0)))), "€")
    val svg = Charts.line(c)
    assertEquals("M".r.findAllIn(svg.split("<path d=\"")(1).takeWhile(_ != '"')).size, 2)
    val json = svg.split("""<script type="application/json">""")(1).split("</script>")(0)
    val data = ujson.read(json)
    assertEquals(data("series")(0)("values")(1), ujson.Null)
    assertEquals(data("labels").arr.size, 4)
  }

  val d = LocalDate.parse("2026-12-07")
  val slots = Forecast.slotsOf(d)
  def flat(p: Double) = slots.map(PricePoint(_, p))
  val cheapThenDear = slots.zipWithIndex.map((t, i) => PricePoint(t, if i < 48 then 50.0 else 250.0))
  val battery = Battery(1.0, 0.5, 0.9, 20.0)

  def panel(z: Zone) =
    val o = Outlook(z, d, List(Forecast.Naive -> Right(flat(100)), Forecast.FromWeather -> Right(cheapThenDear),
      Forecast.Official -> Left("pl load forecast <not> published")), None, Nil, List(Forecast.FromWeather -> 0.7))
    Dashboard.Panel(z, o, o.best.flatMap((m, ps) => BatteryOptimizer.optimize(ps, battery).map(m -> _)),
      List(DayScore(z, Forecast.Naive, d.minusDays(2), 10, 50, 100), DayScore(z, Forecast.Naive, d.minusDays(1), 10, -20, 100)), None)

  test("the page has every zone, the battery strip, and no broken numbers") {
    val page = Dashboard.html(Dashboard.Data(Instant.parse("2026-12-06T10:30:00Z"), d, Zone.values.toList.map(panel)))
    Zone.values.foreach(z => assert(page.contains(s"""id="fc-${z.code}""""), z))
    assert(page.contains("""class="sell""""))
    assert(page.contains("""class="charge""""))
    assert(page.contains("pl load forecast &lt;not&gt; published")) // reasons are shown, escaped
    val markup = page.split("<script>")(0) // the hover script itself mentions Infinity
    assert(!markup.contains("NaN") && !markup.contains("Infinity"))
    assert(page.contains("−20 €"))  // cumulative profit 50, then 30; worst day -20
  }

  test("a method keeps its colour whatever its rank") {
    assertEquals(Dashboard.slot(Forecast.Naive), 1)
    assertEquals(Dashboard.slot(Forecast.FromWeather), 2)
    assertEquals(Dashboard.slot(Forecast.Official), 3)
    assertEquals(Dashboard.slot(Pipeline.PerfectWeather), 4)
  }
