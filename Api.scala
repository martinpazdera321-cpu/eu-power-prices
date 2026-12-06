package power

import cats.effect.IO
import sttp.client4.quick.*
import sttp.model.Uri
import upickle.default.*

import java.time.Instant
import scala.concurrent.duration.*
import scala.util.Try

// The raw JSON shape from api.energy-charts.info (extra fields are ignored)
private final case class ApiResponse(unix_seconds: List[Long], price: List[Double])
    derives ReadWriter

object Api:

  // Today's prices for one zone, retried on temporary failures
  def fetchWithRetry(zone: Zone): IO[Either[FetchError, List[PricePoint]]] =
    withRetry(fetch(zone))

  // Retry temporary failures (rate limit 429, server errors, network) with
  // exponential backoff: wait 1s, then 2s, then give up and return the error.
  def withRetry[A](
      request: IO[Either[FetchError, A]],
      attemptsLeft: Int = 3,
      delay: FiniteDuration = 1.second
  ): IO[Either[FetchError, A]] =
    request.flatMap {
      case Left(err) if isRetryable(err) && attemptsLeft > 1 =>
        IO.sleep(delay) >> withRetry(request, attemptsLeft - 1, delay * 2)
      case result => IO.pure(result)
    }

  // Only temporary problems are worth retrying; bad data will stay bad
  def isRetryable(err: FetchError): Boolean = err match
    case FetchError.Http(_, status) => status == 429 || status >= 500
    case FetchError.Network(_, _)   => true
    case _                          => false

  // GET a URL and return the body. Never throws: every failure becomes a Left(FetchError).
  def get(zone: Zone, url: Uri): IO[Either[FetchError, String]] =
    IO.blocking(quickRequest.get(url).send()).attempt.map {
      case Left(e) => Left(FetchError.Network(zone, e.getMessage))
      case Right(r) if !r.code.isSuccess => Left(FetchError.Http(zone, r.code.code))
      case Right(r) => Right(r.body)
    }

  // Fetch one zone's prices for today
  def fetch(zone: Zone): IO[Either[FetchError, List[PricePoint]]] =
    get(zone, uri"https://api.energy-charts.info/price?bzn=${zone.code}")
      .map(_.flatMap(parse(zone, _)))

  // Pure function: JSON text in, prices or an error out. Easy to test.
  def parse(zone: Zone, body: String): Either[FetchError, List[PricePoint]] =
    Try(read[ApiResponse](body)).toEither.left
      .map(e => FetchError.BadJson(zone, e.getMessage))
      .flatMap { api =>
        val points = api.unix_seconds
          .zip(api.price)
          .map((t, p) => PricePoint(Instant.ofEpochSecond(t), p))
        if points.isEmpty then Left(FetchError.NoData(zone))
        else points.find(p => !plausible(p.eurPerMwh)) match
          case Some(p) => Left(FetchError.BadJson(zone, s"implausible price ${p.eurPerMwh} €/MWh at ${p.time}"))
          case None    => Right(points)
      }

  // A broken feed must not put garbage into the history. Day-ahead prices are capped by
  // the market rules (currently -500 to +4000 €/MWh); this guard is wider so a future
  // change of the caps doesn't block real data, but it stops nonsense like 1e9.
  val PriceGuard = 10000.0
  def plausible(p: Double): Boolean = !p.isNaN && !p.isInfinite && math.abs(p) <= PriceGuard
