package power

import java.time.Instant

// Bidding zones we track. An enum is an algebraic data type (ADT):
// a value is always exactly one of these cases.
// `code` is the price zone, `country` is where the generation/load data comes from
// (for DE-LU we use Germany's data; Luxembourg is tiny next to it).
enum Zone(val code: String, val label: String, val country: String):
  case CZ extends Zone("CZ", "Czechia", "cz")
  case DE extends Zone("DE-LU", "Germany/Luxembourg", "de")
  case AT extends Zone("AT", "Austria", "at")
  case PL extends Zone("PL", "Poland", "pl")

// One price at one moment in time
final case class PricePoint(time: Instant, eurPerMwh: Double)

// One 15-minute slot of history: the price plus the physical drivers behind it.
// Power values are average MW over the slot. None = missing in the source data.
// Residual load = load - wind - solar: the demand that conventional plants must cover.
final case class Slot(
    time: Instant,
    price: Option[Double],
    loadMw: Option[Double],
    residualLoadMw: Option[Double],
    solarMw: Option[Double],
    windOnshoreMw: Option[Double],
    windOffshoreMw: Option[Double]
):
  // Combine with an older copy of the same slot: new values win, gaps are filled from the old one
  def orElse(older: Slot): Slot =
    Slot(
      time,
      price.orElse(older.price),
      loadMw.orElse(older.loadMw),
      residualLoadMw.orElse(older.residualLoadMw),
      solarMw.orElse(older.solarMw),
      windOnshoreMw.orElse(older.windOnshoreMw),
      windOffshoreMw.orElse(older.windOffshoreMw)
    )

  def values: List[Option[Double]] =
    List(price, loadMw, residualLoadMw, solarMw, windOnshoreMw, windOffshoreMw)

  def isComplete: Boolean = values.forall(_.isDefined)

// A continuous block of time with its average price
final case class Window(start: Instant, end: Instant, avgPrice: Double)

// Summary of one zone's day
final case class Stats(
    avg: Double,
    min: PricePoint,
    max: PricePoint,
    negativeCount: Int,
    cheapestWindow: Option[Window]
)

// Everything we calculate for one zone
final case class ZoneResult(stats: Stats, battery: Option[BatteryPlan])

// Everything that can go wrong, as data instead of exceptions (also an ADT)
enum FetchError:
  case Network(zone: Zone, details: String)
  case Http(zone: Zone, status: Int)
  case BadJson(zone: Zone, details: String)
  case NoData(zone: Zone)

  def message: String = this match
    case Network(_, d) => s"network problem ($d)"
    case Http(_, s)    => s"API returned HTTP $s"
    case BadJson(_, d) => s"could not read the data ($d)"
    case NoData(_)     => "no prices published"
