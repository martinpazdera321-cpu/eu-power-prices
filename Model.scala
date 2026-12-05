package power

import java.time.Instant

// Bidding zones we track. An enum is an algebraic data type (ADT):
// a value is always exactly one of these cases.
enum Zone(val code: String, val label: String):
  case CZ extends Zone("CZ", "Czechia")
  case DE extends Zone("DE-LU", "Germany/Luxembourg")
  case AT extends Zone("AT", "Austria")
  case PL extends Zone("PL", "Poland")

// One price at one moment in time
final case class PricePoint(time: Instant, eurPerMwh: Double)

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
