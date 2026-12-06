package power

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.Path
import java.time.Instant
import scala.util.Try

// How complete a zone's history is
final case class Coverage(
    rows: Int,
    first: Option[Instant],
    last: Option[Instant],
    missingSlots: Int,   // 15-minute slots absent between first and last
    incompleteRows: Int  // rows with at least one empty value
)

// History on disk: one CSV file per zone (data/CZ.csv, data/DE.csv, ...).
// CSV opens in Excel, pandas (pd.read_csv) and anything else, with no database to run.
final class Store(dir: Path):

  def file(zone: Zone): Path = dir.resolve(s"$zone.csv")

  // Everything stored for a zone; an absent file just means no history yet
  def load(zone: Zone): IO[Either[String, List[Slot]]] = IO.blocking(loadNow(zone))

  private def loadNow(zone: Zone): Either[String, List[Slot]] =
    SafeFile.read(file(zone)).fold(Right(Nil))(text => Store.fromCsv(text).left.map(e => s"${file(zone)}: $e"))

  // Merge new slots into the stored history and write it back (SafeFile: atomic, one
  // writer at a time). A file we can't read is never overwritten.
  def save(zone: Zone, fresh: List[Slot]): IO[Either[String, List[Slot]]] =
    IO.blocking {
      SafeFile.locked(dir) {
        loadNow(zone).map { old =>
          val merged = Store.merge(old, fresh)
          SafeFile.writeAtomic(file(zone), Store.toCsv(merged))
          merged
        }
      }
    }.attempt.map(_.left.map(e => s"could not write ${file(zone)}: ${e.getMessage}").flatten)

// Pure functions: CSV text <-> slots, merging, coverage. No files involved, easy to test.
object Store:

  val header =
    "time_utc,price_eur_mwh,load_mw,residual_load_mw,solar_mw,wind_onshore_mw,wind_offshore_mw"

  private val SlotSeconds = 900L

  // Plain decimals with a dot, never "1.0E7", so every tool reads them the same way
  private def number(v: Option[Double]): String =
    v.fold("")(x => java.math.BigDecimal.valueOf(x).stripTrailingZeros.toPlainString)

  def toCsv(slots: List[Slot]): String =
    (header :: slots.map(s => (s.time.toString :: s.values.map(number)).mkString(","))).mkString("", "\n", "\n")

  def fromCsv(text: String): Either[String, List[Slot]] =
    val lines = text.linesIterator.filter(_.nonEmpty).toList
    lines match
      case Nil => Right(Nil)
      case first :: _ if first != header => Left(s"unexpected header: $first")
      case _ :: rows =>
        rows.zipWithIndex.traverse { (line, i) =>
          Try {
            val f = line.split(",", -1)
            require(f.length == 7, s"expected 7 columns, found ${f.length}")
            def v(k: Int) = if f(k).isEmpty then None else Some(f(k).toDouble)
            Slot(Instant.parse(f(0)), v(1), v(2), v(3), v(4), v(5), v(6))
          }.toEither.left.map(e => s"line ${i + 2}: ${e.getMessage}")
        }

  // New data replaces old slot by slot; values missing in the new data are kept from the old
  def merge(old: List[Slot], fresh: List[Slot]): List[Slot] =
    val byTime = old.map(s => s.time -> s).toMap
    fresh
      .foldLeft(byTime) { (acc, s) => acc.updated(s.time, acc.get(s.time).fold(s)(s.orElse)) }
      .values
      .toList
      .sortBy(_.time.getEpochSecond)

  def coverage(slots: List[Slot]): Coverage =
    val gaps = slots.sliding(2).collect { case List(a, b) =>
      ((b.time.getEpochSecond - a.time.getEpochSecond) / SlotSeconds - 1).toInt
    }
    Coverage(
      rows = slots.size,
      first = slots.headOption.map(_.time),
      last = slots.lastOption.map(_.time),
      missingSlots = gaps.filter(_ > 0).sum,
      incompleteRows = slots.count(!_.isComplete)
    )

