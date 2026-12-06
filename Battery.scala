package power

import java.time.Instant

// A battery: how much it stores, how fast it charges, how much energy is lost,
// and how much wear each MWh of discharging costs (batteries age with every cycle)
final case class Battery(
    capacityMwh: Double,
    powerMw: Double,
    roundTripEfficiency: Double,
    degradationEurPerMwh: Double = 0.0
):
  // Losses are split evenly between charging and discharging
  val oneWayEfficiency: Double = math.sqrt(roundTripEfficiency)

// What the battery does in one time slot (an ADT)
enum Action:
  case Charge, Discharge, Idle

// A continuous block of the same action, e.g. "Charge 02:00-05:00"
final case class Block(action: Action, start: Instant, end: Instant)

final case class BatteryPlan(
    profitEur: Double,
    schedule: List[(PricePoint, Action)],
    blocks: List[Block]
)

// Finds the most profitable charge/discharge plan for one day.
//
// Method: dynamic programming. The battery's state of charge is split into
// levels (one level = energy moved in one slot at full power). Walking through
// the day slot by slot, we keep the best profit for every possible level.
// In each slot a level can be reached by: staying idle, charging from the level
// below, or discharging from the level above. The battery starts and ends empty,
// so every MWh sold was bought during the same day.
object BatteryOptimizer:

  private final case class Partial(profit: Double, actionsReversed: List[Action])

  def optimize(points: List[PricePoint], battery: Battery): Option[BatteryPlan] =
    points match
      case first :: second :: _ =>
        val slotSeconds = second.time.getEpochSecond - first.time.getEpochSecond
        val slotHours = slotSeconds / 3600.0
        val stepMwh = battery.powerMw * slotHours
        val levels = math.max(1, math.round(battery.capacityMwh / stepMwh).toInt)
        val eff = battery.oneWayEfficiency

        // Before the day starts: only "empty" (level 0) is possible
        val start: Vector[Option[Partial]] =
          Vector.tabulate(levels + 1)(s => if s == 0 then Some(Partial(0.0, Nil)) else None)

        val end = points.foldLeft(start) { (best, point) =>
          val buyCost = point.eurPerMwh * stepMwh / eff     // buy extra to cover losses
          val sellRevenue =                                  // lose some when selling,
            (point.eurPerMwh * eff - battery.degradationEurPerMwh) * stepMwh // and pay for wear
          Vector.tabulate(levels + 1) { s =>
            val idle = best(s).map(p => Partial(p.profit, Action.Idle :: p.actionsReversed))
            val charge =
              if s > 0 then best(s - 1).map(p => Partial(p.profit - buyCost, Action.Charge :: p.actionsReversed))
              else None
            val discharge =
              if s < levels then best(s + 1).map(p => Partial(p.profit + sellRevenue, Action.Discharge :: p.actionsReversed))
              else None
            List(idle, charge, discharge).flatten.maxByOption(_.profit)
          }
        }

        // End of day: battery must be empty again
        end(0).map { p =>
          val schedule = points.zip(p.actionsReversed.reverse)
          BatteryPlan(p.profit, schedule, toBlocks(schedule, slotSeconds))
        }
      case _ => None

  // Merge neighbouring slots with the same action into blocks (Idle is hidden)
  def toBlocks(schedule: List[(PricePoint, Action)], slotSeconds: Long): List[Block] =
    schedule
      .foldLeft(List.empty[Block]) { case (acc, (point, action)) =>
        val slotEnd = point.time.plusSeconds(slotSeconds)
        acc match
          case last :: rest if last.action == action && last.end == point.time =>
            last.copy(end = slotEnd) :: rest
          case _ => Block(action, point.time, slotEnd) :: acc
      }
      .reverse
      .filter(_.action != Action.Idle)

  // What a plan earns at other prices, e.g. a plan made on forecast prices and paid
  // at the real ones. Same cash flows as `optimize`: buy extra to cover losses,
  // lose some when selling, pay wear on every MWh sold.
  def valueAt(actions: List[Action], prices: List[PricePoint], battery: Battery): Double =
    prices match
      case first :: second :: _ =>
        val stepMwh = battery.powerMw * (second.time.getEpochSecond - first.time.getEpochSecond) / 3600.0
        val eff = battery.oneWayEfficiency
        actions.zip(prices).map {
          case (Action.Charge, p)    => -p.eurPerMwh * stepMwh / eff
          case (Action.Discharge, p) => (p.eurPerMwh * eff - battery.degradationEurPerMwh) * stepMwh
          case (Action.Idle, _)      => 0.0
        }.sum
      case _ => 0.0
