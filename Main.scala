package power

import cats.effect.{IO, IOApp}
import cats.syntax.all.*

object Main extends IOApp.Simple:

  val zones: List[Zone] = Zone.values.toList

  def run: IO[Unit] =
    for
      start   <- IO.monotonic
      // parTraverse = fetch all zones at the same time, not one after another
      results <- zones.parTraverse(z => Api.fetchWithRetry(z).map(r => z -> r.map(Analysis.summarize)))
      end     <- IO.monotonic
      _       <- results.traverse_((z, r) => IO.println(Report.zone(z, r) + "\n"))
      avgs     = results.collect { case (z, Right(s)) => z -> s.avg }
      _       <- IO.println(Report.spread(avgs))
      _       <- IO.println(s"Fetched ${zones.size} zones in parallel in ${(end - start).toMillis} ms")
    yield ()
