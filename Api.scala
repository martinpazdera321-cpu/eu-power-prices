package power

import cats.effect.IO
import sttp.client4.quick.*
import upickle.default.*

import java.time.Instant
import scala.util.Try

// The raw JSON shape from api.energy-charts.info (extra fields are ignored)
private final case class ApiResponse(unix_seconds: List[Long], price: List[Double])
    derives ReadWriter

object Api:

  // Fetch one zone. Never throws: every failure becomes a Left(FetchError).
  def fetch(zone: Zone): IO[Either[FetchError, List[PricePoint]]] =
    IO.blocking {
      quickRequest
        .get(uri"https://api.energy-charts.info/price?bzn=${zone.code}")
        .send()
    }.attempt.map {
      case Left(e) => Left(FetchError.Network(zone, e.getMessage))
      case Right(r) if !r.code.isSuccess => Left(FetchError.Http(zone, r.code.code))
      case Right(r) => parse(zone, r.body)
    }

  // Pure function: JSON text in, prices or an error out. Easy to test.
  def parse(zone: Zone, body: String): Either[FetchError, List[PricePoint]] =
    Try(read[ApiResponse](body)).toEither.left
      .map(e => FetchError.BadJson(zone, e.getMessage))
      .flatMap { api =>
        val points = api.unix_seconds
          .zip(api.price)
          .map((t, p) => PricePoint(Instant.ofEpochSecond(t), p))
        if points.isEmpty then Left(FetchError.NoData(zone)) else Right(points)
      }
