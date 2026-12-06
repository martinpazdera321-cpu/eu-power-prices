package power

import cats.effect.unsafe.implicits.global
import cats.syntax.all.*

import java.nio.file.Files
import java.time.Instant

class SafeFileTest extends munit.FunSuite:

  def slot(i: Int) = Slot(Instant.parse("2026-01-01T00:00:00Z").plusSeconds(900L * i), Some(i.toDouble), None, None, None, None, None)

  test("two writers saving at the same moment: no rows lost") {
    val dir = Files.createTempDirectory("safefile")
    val store = Store(dir)
    // 20 saves at once, each adding its own 10 slots: all 200 must survive
    (0 until 20).toList.parTraverse(k => store.save(Zone.CZ, (k * 10 until k * 10 + 10).toList.map(slot))).unsafeRunSync()
    val saved = store.load(Zone.CZ).unsafeRunSync().toOption.get
    assertEquals(saved.size, 200)
  }

  test("no temp files left behind, and a broken file is never overwritten") {
    val dir = Files.createTempDirectory("safefile")
    val store = Store(dir)
    store.save(Zone.CZ, List(slot(1))).unsafeRunSync()
    Files.writeString(store.file(Zone.CZ), "not a csv\n")
    assert(store.save(Zone.CZ, List(slot(2))).unsafeRunSync().isLeft)
    assertEquals(Files.readString(store.file(Zone.CZ)), "not a csv\n")
    assert(Files.list(dir).toArray.map(_.toString).forall(n => !n.endsWith(".tmp")))
  }

  test("garbage prices from a broken feed are refused") {
    val ok = """{"unix_seconds":[1767222000],"price":[85.5]}"""
    val bad = """{"unix_seconds":[1767222000],"price":[1e9]}"""
    assert(Api.parse(Zone.CZ, ok).isRight)
    assert(Api.parse(Zone.CZ, bad).left.exists(_.message.contains("implausible")))
    assert(History.parsePrices(Zone.CZ, bad).isLeft)
    assert(History.parsePrices(Zone.CZ, ok).isRight)
    assert(Api.plausible(-500) && Api.plausible(4000) && !Api.plausible(Double.NaN))
  }
