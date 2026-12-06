package power

import java.time.{Instant, LocalDate}
import scala.collection.immutable.TreeMap

class HistoryTest extends munit.FunSuite:

  val t0 = Instant.parse("2025-09-30T22:00:00Z")
  def at(minutes: Int): Instant = t0.plusSeconds(minutes * 60L)
  def secs(minutes: Int): Long = at(minutes).getEpochSecond

  def slot(minutes: Int, price: Option[Double] = Some(50.0), load: Option[Double] = Some(1000.0)) =
    Slot(at(minutes), price, load, Some(800.0), Some(0.0), Some(200.0), Some(0.0))

  val powerJson =
    s"""{"unix_seconds":[${secs(0)},${secs(15)}],
       | "production_types":[
       |   {"name":"Load","data":[1000.5,null]},
       |   {"name":"Residual load","data":[800,810]},
       |   {"name":"Solar","data":[0,0]},
       |   {"name":"Wind onshore","data":[200.5,190]}
       | ]}""".stripMargin

  test("power JSON: null is missing, an absent source is zero") {
    val p = History.parsePower(Zone.CZ, powerJson).toOption.get
    assertEquals(p.value(History.Load, 0), Some(1000.5))
    assertEquals(p.value(History.Load, 1), None)                 // null in the data
    assertEquals(p.value(History.WindOffshore, 0), Some(0.0))    // Czechia has no offshore wind
  }

  test("power JSON without load is rejected, not silently zero") {
    val json = s"""{"unix_seconds":[${secs(0)}],"production_types":[{"name":"Solar","data":[0]}]}"""
    assert(History.parsePower(Zone.CZ, json).isLeft)
  }

  test("series with the wrong length are rejected") {
    val json = s"""{"unix_seconds":[${secs(0)}],"price":[1,2]}"""
    assert(History.parsePrices(Zone.CZ, json).isLeft)
  }

  test("an hourly price covers all four 15-minute slots of its hour") {
    val prices = TreeMap(at(0) -> Some(40.0), at(60) -> Some(70.0))
    val power = History.Power((0 until 120 by 15).map(at).toList, Map(History.Load -> List.fill(8)(Some(1.0))))
    val slots = History.join(prices, power)
    assertEquals(slots.map(_.price), List.fill(4)(Some(40.0)) ++ List.fill(4)(Some(70.0)))
  }

  test("15-minute prices are joined slot by slot") {
    val prices = TreeMap(at(0) -> Some(10.0), at(15) -> Some(20.0))
    val power = History.parsePower(Zone.CZ, powerJson).toOption.get
    val slots = History.join(prices, power)
    assertEquals(slots.map(_.price), List(Some(10.0), Some(20.0)))
    assertEquals(slots.map(_.loadMw), List(Some(1000.5), None))
  }

  test("months split a range at calendar month boundaries") {
    def d(s: String) = LocalDate.parse(s)
    assertEquals(
      History.months(d("2026-01-20"), d("2026-03-05")),
      List(
        d("2026-01-20") -> d("2026-01-31"),
        d("2026-02-01") -> d("2026-02-28"),
        d("2026-03-01") -> d("2026-03-05")
      )
    )
  }

  test("CSV round trip keeps every value, including empty ones") {
    val slots = List(slot(0), slot(15, price = None), slot(30, load = Some(56390.6)))
    assertEquals(Store.fromCsv(Store.toCsv(slots)), Right(slots))
  }

  test("CSV numbers are plain decimals, never scientific notation") {
    val csv = Store.toCsv(List(slot(0, load = Some(12345678.9))))
    assert(csv.contains(",12345678.9,"), csv)
  }

  test("a corrupt CSV is an error, not an empty history") {
    assert(Store.fromCsv(Store.header + "\nnot,a,row\n").isLeft)
    assert(Store.fromCsv("wrong header\n").isLeft)
  }

  test("merge: new values win, missing new values keep the old ones") {
    val old = List(slot(0, price = Some(1.0)), slot(15, load = Some(5.0)))
    val fresh = List(slot(15, price = Some(2.0), load = None), slot(30))
    val merged = Store.merge(old, fresh)
    assertEquals(merged.map(_.time), List(at(0), at(15), at(30)))
    assertEquals(merged(1).price, Some(2.0))
    assertEquals(merged(1).loadMw, Some(5.0))
  }

  test("coverage counts missing slots and incomplete rows") {
    val c = Store.coverage(List(slot(0), slot(15), slot(60, price = None)))
    assertEquals(c.rows, 3)
    assertEquals(c.missingSlots, 2) // 30 and 45 are absent
    assertEquals(c.incompleteRows, 1)
  }

  test("date range: defaults to the last 7 days and never goes past today") {
    val today = LocalDate.parse("2026-12-05")
    assertEquals(Main.parseRange(Nil, today), Right(LocalDate.parse("2026-11-29") -> today))
    assertEquals(Main.parseRange(List("2026-12-01", "2027-01-01"), today), Right(LocalDate.parse("2026-12-01") -> today))
    assert(Main.parseRange(List("2026-12-06"), today).isLeft)
    assert(Main.parseRange(List("yesterday"), today).isLeft)
  }
