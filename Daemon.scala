package power

import cats.effect.IO

import java.time.{Instant, LocalTime}
import scala.concurrent.duration.*

// DAEMON: run the daily pipeline now, then every day at a fixed time, forever (moved out of
// Pipeline.scala; Pipeline exports everything here, so `Pipeline.daemon` still works).
object Daemon:
  import Fundamentals.Market

  // ---- Daemon: run every day at a fixed time, forever ----

  // How long until the next `at` o'clock (Prague time)
  def untilNext(now: Instant, at: LocalTime): FiniteDuration =
    val local = now.atZone(Market)
    val todayAt = local.toLocalDate.atTime(at).atZone(Market)
    val next = if todayAt.isAfter(local) then todayAt else todayAt.plusDays(1)
    (next.toInstant.toEpochMilli - now.toEpochMilli).millis

  // Run now, then every day at `at`. A failed run is reported and the loop carries on.
  def daemon(at: LocalTime, s: Settings): IO[Nothing] =
    val once = Pipeline.daily(s).flatMap {
      case Left(err) => IO.println(s"Run failed: $err")
      case Right(text) => IO.println(text)
    }.handleErrorWith(e => IO.println(s"Run crashed: ${e.getMessage}"))
    val wait = IO.realTimeInstant.flatMap { now =>
      val d = untilNext(now, at)
      IO.println(s"Next run in ${d.toHours} h ${d.toMinutes % 60} min (every day at $at Prague time). Ctrl-C to stop.") >> IO.sleep(d)
    }
    (once >> wait).foreverM
