package power

import cats.effect.IO
import cats.syntax.all.*
import sttp.client4.quick.*

import java.time.{Instant, LocalDate}
import scala.concurrent.duration.*
import scala.util.Try

// FORECAST stage: tomorrow's prices, per zone, by more than one method.
// A forecaster is a plain function: history (+ optional inputs) -> prices for a day,
// or the reason it can't make one. A new method (e.g. weather-based) is just another
// function with the same shape.
object Forecast:
  import Fundamentals.Market

  val Naive = Method.Naive               // same prices as the day before
  val FromWeather = Method.FromWeather   // merit-order curve x residual load predicted from weather
  val Official = Method.Official         // merit-order curve x the TSOs' official forecasts

  // Every 15-minute slot of a market day (92 or 100 on clock-change days)
  def slotsOf(d: LocalDate): List[Instant] =
    val start = d.atStartOfDay(Market).toInstant
    val end = d.plusDays(1).atStartOfDay(Market).toInstant
    Iterator.iterate(start)(_.plusSeconds(900)).takeWhile(_.isBefore(end)).toList

  // Naive: each slot costs what the same clock time cost the day before.
  // Surprisingly hard to beat, so every smarter method has to prove itself against it.
  def naive(zone: Zone, d: LocalDate, history: Map[Zone, List[Slot]]): Either[String, List[PricePoint]] =
    val prices = history(zone).flatMap(s => s.price.map(s.time -> _)).toMap
    slotsOf(d).traverse { t =>
      prices.get(t.atZone(Market).minusDays(1).toInstant).map(PricePoint(t, _))
    }.toRight(s"prices for ${d.minusDays(1)} are missing")

  // Fundamental: the merit-order curve (fitted on the days before `d`) applied to a
  // forecast of residual load. Give it the real residual load and you get the best case:
  // what this model would do with a perfect weather forecast.
  def fundamental(
      zone: Zone,
      d: LocalDate,
      driver: Driver,
      history: Map[Zone, List[Slot]],
      residualLoad: Map[Instant, Double],
      trainDays: Int
  ): Either[String, List[PricePoint]] =
    for
      curve <- Fundamentals
        .curveFor(Fundamentals.samples(zone, driver, history), d, trainDays)
        .toRight("not enough history to fit a curve")
      points <- slotsOf(d)
        .traverse(t => residualLoad.get(t).map(mw => PricePoint(t, curve.price(mw))))
        .toRight(s"residual load forecast for $d is incomplete")
    yield points

  // Residual load per slot for a driver, from per-country residual load
  def driverLoad(zone: Zone, driver: Driver, byCountry: Map[Zone, Map[Instant, Double]]): Either[String, Map[Instant, Double]] =
    driver match
      case Driver.Own => byCountry.get(zone).toRight(s"no residual load forecast for ${zone.code}")
      case Driver.Regional =>
        Zone.values.toList
          .traverse(z => byCountry.get(z).toRight(s"no residual load forecast for ${z.code}"))
          .map(maps => maps.head.keySet.filter(t => maps.forall(_.contains(t))).map(t => t -> maps.map(_(t)).sum).toMap)

  // ---- Official forecasts (TSOs via Energy-Charts) ----

  // Generation sources per country (Czechia and Austria have no offshore wind)
  def sources(zone: Zone): List[String] = zone match
    case Zone.CZ | Zone.AT => List("solar", "wind_onshore")
    case _                 => List("solar", "wind_onshore", "wind_offshore")

  // Pure: forecast JSON -> value per timestamp (null values left out)
  def parseForecast(zone: Zone, body: String): Either[FetchError, Map[Instant, Double]] =
    Try {
      val json = ujson.read(body)
      val ts = json("unix_seconds").arr.map(t => Instant.ofEpochSecond(t.num.toLong))
      val vs = json("forecast_values").arr
      require(ts.size == vs.size, s"${ts.size} timestamps but ${vs.size} values")
      ts.zip(vs).collect { case (t, v) if !v.isNull => t -> v.num }.toMap
    }.toEither.left.map(e => FetchError.BadJson(zone, e.getMessage))

  private def fetchSeries(zone: Zone, source: String): IO[Either[FetchError, Map[Instant, Double]]] =
    IO.sleep(History.pause) >> Api.withRetry(
      Api.get(
        zone,
        uri"https://api.energy-charts.info/public_power_forecast?country=${zone.country}&production_type=$source&forecast_type=day-ahead"
      ).map(_.flatMap(parseForecast(zone, _))),
      attemptsLeft = 5,
      delay = 2.seconds
    )

  // Official day-ahead residual load forecast (load - solar - wind) for a whole day,
  // or the first thing that's missing. Stops at the first gap: no partial guesses.
  def officialResidualLoad(zone: Zone, d: LocalDate): IO[Either[String, Map[Instant, Double]]] =
    val slots = slotsOf(d)
    ("load" :: sources(zone))
      .foldLeftM(Right(Map.empty): Either[String, Map[String, Map[Instant, Double]]]) {
        case (Right(acc), source) =>
          fetchSeries(zone, source).map {
            case Left(err)                         => Left(s"${zone.country} $source forecast: ${err.message}")
            case Right(m) if slots.forall(m.contains) => Right(acc + (source -> m))
            case Right(_)                          => Left(s"${zone.country} $source forecast for $d not published yet")
          }
        case (failed, _) => IO.pure(failed)
      }
      .map(_.map(series => slots.map(t => t -> (series("load")(t) - sources(zone).map(series(_)(t)).sum)).toMap))
