package power

import cats.effect.{IO, IOApp}
import cats.syntax.all.*

object Main extends IOApp.Simple:

  val zones: List[Zone] = Zone.values.toList

  // 1 MWh battery that fills in 2 hours, keeps 90% of the energy round-trip,
  // and wears by ~20 EUR per MWh discharged (so tiny price wiggles aren't worth trading)
  val battery = Battery(
    capacityMwh = 1.0,
    powerMw = 0.5,
    roundTripEfficiency = 0.9,
    degradationEurPerMwh = 20.0
  )

  def analyse(points: List[PricePoint]): ZoneResult =
    ZoneResult(Analysis.summarize(points), BatteryOptimizer.optimize(points, battery))

  def run: IO[Unit] =
    for
      start   <- IO.monotonic
      // parTraverse = fetch all zones at the same time, not one after another
      results <- zones.parTraverse(z => Api.fetchWithRetry(z).map(r => z -> r.map(analyse)))
      end     <- IO.monotonic
      _       <- results.traverse_((z, r) => IO.println(Report.zone(z, r, battery) + "\n"))
      avgs     = results.collect { case (z, Right(r)) => z -> r.stats.avg }
      profits  = results.collect { case (z, Right(ZoneResult(_, Some(p)))) => z -> p.profitEur }
      _       <- IO.println(Report.spread(avgs))
      _       <- IO.println(Report.bestBatteryZone(profits))
      _       <- IO.println(s"Fetched ${zones.size} zones in parallel in ${(end - start).toMillis} ms")
    yield ()
