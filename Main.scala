package power

import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all.*

import java.nio.file.Paths
import java.time.{LocalDate, LocalTime, ZoneId}
import scala.util.Try

object Main extends IOApp:

  val zones: List[Zone] = Zone.values.toList
  val store = Store(Paths.get("data"))

  // 1 MWh battery that fills in 2 hours, keeps 90% of the energy round-trip,
  // and wears by ~20 EUR per MWh discharged (so tiny price wiggles aren't worth trading)
  val battery = Battery(
    capacityMwh = 1.0,
    powerMw = 0.5,
    roundTripEfficiency = 0.9,
    degradationEurPerMwh = 20.0
  )

  val usage =
    """Usage:
      |  scala run .                                  today's report
      |  scala run . -- collect                       save the last 7 days of history to data/
      |  scala run . -- collect 2026-01-01            save from that day until today
      |  scala run . -- collect 2026-01-01 2026-06-30 save that date range
      |  scala run . -- model                         fundamental price model on the saved history
      |  scala run . -- daily                         full pipeline once: data, forecasts, battery plan, track record
      |  scala run . -- daemon                        run the daily pipeline now and every day at 10:30
      |  scala run . -- daemon 09:00                  ... every day at 09:00 (Prague time)
      |  scala run . -- lear-tune                     choose LEAR smoothing on validation days (Jul 16 - Sep 6 2026)
      |  scala run . -- backtest                      replay the last 90 days: forecasts -> battery -> real profit
      |  scala run . -- dashboard                     charts page from the saved data -> reports/dashboard.html""".stripMargin

  def run(args: List[String]): IO[ExitCode] = args match
    case Nil => report.as(ExitCode.Success)
    case "collect" :: dates =>
      parseRange(dates, today()) match
        case Right((from, to)) => collect(from, to)
        case Left(msg)         => IO.println(s"$msg\n\n$usage").as(ExitCode.Error)
    case "model" :: Nil => model
    case "daily" :: Nil =>
      Pipeline.daily(settings).flatMap {
        case Right(text) => IO.println("\n" + text).as(ExitCode.Success)
        case Left(err)   => IO.println(s"ERROR $err").as(ExitCode.Error)
      }
    case "daemon" :: time =>
      def parseTime(t: String) = Try(LocalTime.parse(t)).toEither.left.map(_ => s"Not a time (use HH:MM): $t")
      time.headOption.fold(Right(LocalTime.of(10, 30)))(parseTime) match
        case Right(at) => Pipeline.daemon(at, settings)
        case Left(msg) => IO.println(s"$msg\n\n$usage").as(ExitCode.Error)
    case "backtest" :: Nil => backtest
    case "lear-tune" :: Nil => learTune
    case "dashboard" :: Nil =>
      IO.realTimeInstant.flatMap(now => Dashboard.offline(settings, today(), now)).flatMap {
        case Right(file) => IO.println(s"Dashboard written: ${file.toAbsolutePath}").as(ExitCode.Success)
        case Left(err)   => IO.println(s"ERROR $err").as(ExitCode.Error)
      }
    case _ => IO.println(usage).as(ExitCode.Error)

  // The market's calendar day (prices are published per local day)
  def today(): LocalDate = LocalDate.now(ZoneId.of("Europe/Prague"))

  // Pure: command-line dates -> a valid range. Days after today have no data yet.
  def parseRange(dates: List[String], today: LocalDate): Either[String, (LocalDate, LocalDate)] =
    def date(s: String) = Try(LocalDate.parse(s)).toEither.left.map(_ => s"Not a date (use YYYY-MM-DD): $s")
    val range = dates match
      case Nil            => Right((today.minusDays(6), today))
      case List(from)     => date(from).map(f => (f, today))
      case List(from, to) => (date(from), date(to)).tupled
      case _              => Left("collect takes at most two dates")
    range.flatMap { (from, to) =>
      val end = if to.isAfter(today) then today else to
      if from.isAfter(end) then Left(s"Start date $from is after the end date $end") else Right((from, end))
    }

  def collect(from: LocalDate, to: LocalDate): IO[ExitCode] =
    for
      _       <- IO.println(s"Collecting $from .. $to for ${zones.map(_.code).mkString(", ")} ...")
      // One zone after another: the API rate-limits bursts of requests
      results <- zones.traverse(z => History.collect(z, from, to, store).map(z -> _))
      _       <- IO.println("Weather (forecasts as issued the day before):")
      weather <- zones.traverse(z => Weather.collect(z, from, to, weatherStore).map(z -> _))
      _       <- weather.traverse_ { (z, result) =>
                   val line = result.fold(e => s"ERROR $e", n => s"$n hourly rows -> ${weatherStore.file(z)}")
                   IO.println(s"  ${z.code}: $line")
                 }
      market  <- MarketSignals.update(marketDir)
      _       <- IO.println(s"Market signals: $market -> $marketDir")
      stored  <- zones.traverse(z => store.load(z).map(z -> _))
      _       <- results.traverse_((z, r) => IO.println(Report.collected(z, r, store.file(z))))
      _       <- IO.println("\n" + Report.coverage(stored))
    yield if results.forall(_._2.isRight) then ExitCode.Success else ExitCode.Error

  // Model settings: each curve is fitted on the 60 days before the day it explains,
  // and the backtest covers the last 90 complete days
  val TrainDays = 60
  val TestDays = 90

  val weatherStore = WeatherStore(Paths.get("data", "weather"))
  val marketDir = Paths.get("data", "market")

  val settings = Settings(
    store = store,
    weatherStore = weatherStore,
    marketDir = marketDir,
    record = TrackRecord(Paths.get("data", "forecasts.csv")),
    reportsDir = Paths.get("reports"),
    battery = battery,
    trainDays = TrainDays,
    testDays = TestDays
  )

  def backtest: IO[ExitCode] =
    zones.traverse(z => store.load(z).map(z -> _)).flatMap { loaded =>
      loaded.collect { case (z, Left(err)) => s"${z.code}: $err" } match
        case errors if errors.nonEmpty => IO.println(errors.mkString("\n")).as(ExitCode.Error)
        case _ =>
          val history = loaded.collect { case (z, Right(slots)) => z -> slots }.toMap
          zones.traverse(z => weatherStore.load(z).map(z -> _)).flatMap { weather =>
            val rows = weather.collect { case (z, Right(r)) => z -> r }.toMap
            IO.blocking(Pipeline.backtest(history, rows, today(), settings, research = true))
              .flatMap(result => IO.println(Report.backtest(TestDays, TrainDays, result))).as(ExitCode.Success)
          }
    }

  // LEAR smoothing chosen on validation days before the 90-day backtest window
  def learTune: IO[ExitCode] =
    val (from, to) = (LocalDate.parse("2026-07-16"), LocalDate.parse("2026-09-06"))
    val loadPrices = zones.traverse(z => store.load(z).map(z -> _))
    val loadWeather = zones.traverse(z => weatherStore.load(z).map(z -> _))
    (loadPrices, loadWeather).tupled.flatMap { (loaded, weather) =>
      val history = loaded.collect { case (z, Right(x)) => z -> x }.toMap
      val rows = weather.collect { case (z, Right(r)) => z -> r }.toMap
      for
        result <- IO.blocking(LearTune.run(history, rows, from, to, settings))
        _      <- IO.println(LearTune.report(result, from, to))
      yield ExitCode.Success
    }

  def model: IO[ExitCode] =
    zones.traverse(z => store.load(z).map(z -> _)).flatMap { loaded =>
      val errors = loaded.collect { case (z, Left(err)) => s"${z.code}: $err" }
      val history = loaded.collect { case (z, Right(slots)) => z -> slots }.toMap
      if errors.nonEmpty then IO.println(errors.mkString("\n")).as(ExitCode.Error)
      else if history.values.exists(_.isEmpty) then
        IO.println("No history yet. Run first:  scala run . -- collect 2025-09-01").as(ExitCode.Error)
      else
        val models = zones.map(z => z -> ZoneModel.analyse(z, history, today(), TrainDays, TestDays))
        IO.println(Report.modelIntro(TrainDays, TestDays)) >>
          models.traverse_((z, m) => IO.println(Report.model(z, m) + "\n")).as(ExitCode.Success)
    }

  def analyse(points: List[PricePoint]): ZoneResult =
    ZoneResult(Analysis.summarize(points), BatteryOptimizer.optimize(points, battery))

  def report: IO[Unit] =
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
