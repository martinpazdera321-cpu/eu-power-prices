package power

import cats.effect.IO
import cats.syntax.all.*

import java.nio.file.Path
import java.time.{Instant, LocalDate}

// Settings for one run of the system
final case class Settings(
    store: Store,
    weatherStore: WeatherStore,
    marketDir: Path,
    record: TrackRecord,
    reportsDir: Path,
    battery: Battery,
    trainDays: Int,   // days each merit-order curve is fitted on
    testDays: Int     // days the backtest replays
)

// Tomorrow, for one zone: every forecast (or why it's missing), the real prices
// once published, and how each forecast's battery plan does at those real prices
final case class Outlook(
    zone: Zone,
    day: LocalDate,
    forecasts: List[(Method, Either[String, List[PricePoint]])],
    actual: Option[List[PricePoint]],
    scores: List[DayScore],
    ranking: List[(Method, Double)] = Nil, // methods by recent backtest capture, best first (for display)
    followed: Option[Choice] = None, // the method the battery follows, and why (Pipeline.choose)
    shadow: List[(Method, Either[String, List[PricePoint]])] = Nil // logged and scored, never traded on
):
  // The forecast the battery plans on: the chosen method if it's available today; otherwise
  // the best-ranked available one; without either, the last available of naive -> weather -> official.
  def best: Option[(Method, List[PricePoint])] =
    val available = forecasts.collect { case (m, Right(p)) => m -> p }.toMap
    followed.map(_.method).filter(available.contains).map(m => m -> available(m))
      .orElse(ranking.map(_._1).collectFirst { case m if available.contains(m) => m -> available(m) })
      .orElse(forecasts.reverse.collectFirst { case (m, Right(p)) => m -> p })

// The whole system, one stage after another:
//   INGEST -> STORE -> INPUTS -> FORECAST -> STRATEGY -> EVALUATE -> REPORT
object Pipeline:
  // Parts that live in their own files, still reachable as Pipeline.xxx
  export Selection.*
  export Backtest.*
  export Daemon.*

  import Fundamentals.day

  val zones: List[Zone] = Zone.values.toList

  private def step(n: Int, text: String) = IO.println(s"[$n/7] $text")

  // One full daily run. Returns the report text (also written to reports/).
  def daily(s: Settings): IO[Either[String, String]] =
    for
      now      <- IO.realTimeInstant
      today     = day(now)
      tomorrow  = today.plusDays(1)
      _        <- step(1, s"Ingest: updating history for ${today.minusDays(2)} .. $today")
      ingest   <- zones.traverse(z => History.collect(z, today.minusDays(2), today, s.store).map(z -> _))
      _        <- step(1, s"Ingest: day-ahead prices for $tomorrow")
      published <- zones.traverse(z => publishTomorrow(z, tomorrow, s.store).map(z -> _))
      _        <- step(1, s"Ingest: weather (forecasts as issued the day before, and the forecast for $tomorrow)")
      weatherIn <- zones.traverse(z => ingestWeather(z, today, tomorrow, s.weatherStore).map(z -> _))
      _        <- step(1, "Ingest: market signals (gas, installed capacity)")
      market   <- MarketSignals.update(s.marketDir)
      _        <- step(2, "Store: loading history")
      loaded   <- zones.traverse(z => s.store.load(z).map(z -> _))
      result   <- loaded.collect { case (z, Left(e)) => s"${z.code}: $e" } match
        case errors if errors.nonEmpty => IO.pure(Left(errors.mkString("\n")))
        case _ =>
          val history = loaded.collect { case (z, Right(slots)) => z -> slots }.toMap
          for
            _        <- step(3, "Inputs: official forecasts, and our own forecast from the weather")
            official <- zones.traverse(z => Forecast.officialResidualLoad(z, tomorrow).map(z -> _))
            weather  <- zones.traverse(z => s.weatherStore.load(z).map(z -> _))
            hourly = weather.map { (z, rows) =>
              z -> rows.flatMap(r => WeatherModel(z, history(z), r).predict(tomorrow, s.trainDays))
            }.toMap
            fromWeather = hourly.map((z, h) => z -> h.map(WeatherModel.residualBySlot(tomorrow, _)))
            lear = learForecasts(history, hourly, tomorrow)
            _        <- step(4, s"Forecast: ranking methods on the last $RankDays days, then forecasting $tomorrow")
            // Minutes of number crunching: on a blocking thread, so the daemon's timers stay on time
            weatherOk = weather.collect { case (z, Right(rows)) => z -> rows }.toMap
            recent   <- IO.blocking(backtest(history, weatherOk, today, s.copy(testDays = RankDays)))
            ranking   = rank(recent.scores)
            _        <- step(5, "Strategy: battery plans on each zone's best method")
            outlooks  = zones.map { z =>
                          val weights = Combine.weights(recent.scores, z, tomorrow)
                          val shadow = ShapeMix.weightsFor(recent.shapeErrors.getOrElse(z, Map.empty), tomorrow)
                          outlook(z, tomorrow, today, history, official.toMap, fromWeather, s, weights, lear(z), shadow)
                            .copy(ranking = ranking.getOrElse(z, Nil), followed = choose(recent.scores, z))
                        }
            _        <- step(6, "Evaluate: logging forecasts, scoring the track record")
            logged   <- logForecasts(now, tomorrow, outlooks, s.record)
            log      <- s.record.load
            scores    = log.toOption.toList.flatMap(TrackRecord.scoreLog(_, history, s.battery))
            signals  <- MarketSignals.load(s.marketDir)
            summary   = TrackRecord.summarize(scores)
            text      = Report.daily(now, ingest, published, outlooks, logged, summary, log.left.toOption, s.battery) +
                          "\n\n" + Report.ingestNotes(weatherIn, market) + "\n\n" + Report.market(signals) +
                          s"\n\nLast $RankDays days. " + Significance.brief(Significance.all(recent.scores))
            _        <- step(7, s"Report: ${s.reportsDir.resolve(s"$today.txt")}")
            _        <- writeReport(s.reportsDir, today, text)
            page     <- Dashboard.write(s.reportsDir, Dashboard.html(Dashboard.build(now, outlooks, recent.scores, history, today, s)))
            _        <- step(7, s"Dashboard: $page (open it in a browser)")
          yield Right(text)
    yield result

  // Weather for the last days (as forecast the day before) and today's forecast for tomorrow
  private def ingestWeather(zone: Zone, today: LocalDate, tomorrow: LocalDate, store: WeatherStore): IO[String] =
    for
      past <- Weather.collect(zone, today.minusDays(2), today, store)
      next <- Weather.fetchForecast(zone, tomorrow).flatMap {
        case Right(rows) => store.save(zone, rows).map(_.left.map(e => e))
        case Left(err)   => IO.pure(Left(err.message))
      }
    yield (past, next) match
      case (Right(_), Right(_)) => "ok"
      case (Left(e), _)         => s"ERROR $e"
      case (_, Left(e))         => s"ERROR forecast for $tomorrow: $e"

  // Save tomorrow's real prices into history if the auction result is out
  private def publishTomorrow(zone: Zone, d: LocalDate, store: Store): IO[String] =
    History.fetchPublishedPrices(zone, d).flatMap {
      case Right(Some(slots)) => store.save(zone, slots).map(_.fold(e => s"ERROR $e", _ => "published"))
      case Right(None)        => IO.pure("not published yet (the auction result comes out around 13:00)")
      case Left(err)          => IO.pure(s"ERROR ${err.message}")
    }

  // Pure: all forecasts for one zone and day, and scores if the real prices are known
  def outlook(
      zone: Zone,
      d: LocalDate,
      today: LocalDate,
      history: Map[Zone, List[Slot]],
      official: Map[Zone, Either[String, Map[Instant, Double]]],
      weather: Map[Zone, Either[String, Map[Instant, Double]]],
      s: Settings,
      mixWeights: Map[Method, Double] = Map.empty, // from the recent track record; empty = equal weights
      lear: Either[String, List[PricePoint]] = Left("not computed"),
      shadowWeights: Map[Method, Double] = Map.empty // the shape mix's weights; empty = no shadow forecast
  ): Outlook =
    val driver = ZoneModel.analyse(zone, history, today, s.trainDays, s.testDays).map(_.driver)
    val naive = Forecast.naive(zone, d, history)
    val fromWeather = viaDriver(zone, d, driver, weather, history, s.trainDays)
    val inputs = Combine.inputsOf(List(Forecast.Naive -> naive, Forecast.FromWeather -> fromWeather, Lear.Name -> lear))
    val forecasts = List(
      Forecast.Naive -> naive,
      Forecast.FromWeather -> fromWeather,
      Lear.Name -> lear,
      Combine.Mix -> Combine.mix(inputs, if mixWeights.isEmpty then Combine.Inputs.map(_ -> 1.0).toMap else mixWeights),
      Forecast.Official -> viaDriver(zone, d, driver, official, history, s.trainDays)
    )
    val actual = realPrices(zone, d, history)
    val scores = actual.toList.flatMap { real =>
      val prices = real.map(p => p.time -> p.eurPerMwh).toMap
      forecasts.collect { case (m, Right(f)) => TrackRecord.scoreDay(zone, m, d, f, prices, s.battery) }.flatten
    }
    val shadow = Option.when(shadowWeights.nonEmpty)(ShapeMix.Name -> Combine.mix(inputs, shadowWeights)).toList
    Outlook(zone, d, forecasts, actual, scores, shadow = shadow)

  // Fundamental forecast from per-country residual load (official or weather-based).
  // The regional model needs all four countries; if one is missing, say which.
  def viaDriver(
      zone: Zone,
      d: LocalDate,
      driver: Option[Driver],
      residualByCountry: Map[Zone, Either[String, Map[Instant, Double]]],
      history: Map[Zone, List[Slot]],
      trainDays: Int
  ): Either[String, List[PricePoint]] =
    for
      dr <- driver.toRight("not enough history for the fundamental model")
      needed = if dr == Driver.Own then List(zone) else zones
      _  <- needed.traverse(z => residualByCountry.getOrElse(z, Left(s"no input for ${z.code}")))
              .left.map(err => if dr == Driver.Regional then s"uses the regional model, which needs all four countries; $err" else err)
      rl <- Forecast.driverLoad(zone, dr, residualByCountry.collect { case (z, Right(m)) => z -> m })
      f  <- Forecast.fundamental(zone, d, dr, history, rl, trainDays)
    yield f

  // LEAR forecasts for day d in every zone, from the weather model's hourly predictions.
  // The regional input needs all four countries' predictions.
  def learForecasts(
      history: Map[Zone, List[Slot]],
      hourly: Map[Zone, Either[String, Map[Instant, Components]]],
      d: LocalDate,
      actual: Option[Map[Zone, Map[Instant, Lear.Exo]]] = None
  ): Map[Zone, Either[String, List[PricePoint]]] =
    val missing = zones.collect { case z if !hourly.get(z).exists(_.isRight) => z.code }
    val exo = Lear.forecastExo(hourly.collect { case (z, Right(h)) => z -> h })
    val real = actual.getOrElse(Lear.actualExo(history))
    zones.map { z =>
      z -> (if missing.nonEmpty then Left(s"needs the weather forecast of all four countries; missing ${missing.mkString(", ")}")
            else Lear.Model(z, history, real).forecast(d, exo.getOrElse(z, Map.empty)))
    }.toMap

  // A day's real prices, only if every slot is there
  def realPrices(zone: Zone, d: LocalDate, history: Map[Zone, List[Slot]]): Option[List[PricePoint]] =
    val prices = history.getOrElse(zone, Nil).flatMap(s => s.price.map(s.time -> _)).toMap
    Forecast.slotsOf(d).traverse(t => prices.get(t).map(PricePoint(t, _)))

  // Only forecasts made before the auction closes are logged: those are the ones that count
  private def logForecasts(now: Instant, d: LocalDate, outlooks: List[Outlook], record: TrackRecord): IO[Either[String, Boolean]] =
    if !now.isBefore(TrackRecord.gateClosure(d)) then IO.pure(Right(false))
    else
      val rows = for
        o                        <- outlooks
        case (method, Right(ps)) <- o.forecasts ++ o.shadow
        p                        <- ps
      yield Logged(now, o.zone, method, p.time, p.eurPerMwh)
      record.save(rows).map(_.map(_ => true))

  private def writeReport(dir: Path, d: LocalDate, text: String): IO[Unit] =
    IO.blocking(SafeFile.writeAtomic(dir.resolve(s"$d.txt"), text + "\n"))

