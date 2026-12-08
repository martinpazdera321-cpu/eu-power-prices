package power

import cats.syntax.all.*

import java.time.{Instant, LocalDate}

// BACKTEST: replay past days through FORECAST -> STRATEGY -> EVALUATE (moved out of
// Pipeline.scala; Pipeline exports everything here, so `Pipeline.backtest` etc. still work).
object Backtest:
  import Fundamentals.day

  // ---- Backtest: replay the last days through FORECAST -> STRATEGY -> EVALUATE ----

  val PerfectWeather = Method.PerfectWeather

  // How close the weather model's megawatts were to reality, over the backtest days
  final case class WeatherAccuracy(zone: Zone, hours: Int, avgLoad: Double, load: Double, solar: Double, wind: Double, residual: Double)

  final case class BacktestResult(
      scores: List[DayScore],
      weather: List[WeatherAccuracy],
      shapeErrors: Map[Zone, Map[(Method, LocalDate), Double]] = Map.empty // for the shadow mix (ShapeMix.scala)
  )

  // Replays each past day the way the daily run would have seen it:
  //   naive            yesterday's prices
  //   weather          curve x residual load predicted from the day-before weather forecast
  //   perfect weather  curve x the real residual load: the ceiling for this model
  // Curves and weather models are only ever trained on days before the day they predict.
  def backtest(
      history: Map[Zone, List[Slot]],
      weather: Map[Zone, List[WeatherRow]],
      today: LocalDate,
      s: Settings,
      research: Boolean = false // also replay the research methods (ProfitMix.scala)
  ): BacktestResult =
    val models = Pipeline.zones.map(z => z -> WeatherModel(z, history(z), weather.getOrElse(z, Nil))).toMap
    val drivers = Pipeline.zones.map(z => z -> ZoneModel.analyse(z, history, today, s.trainDays, s.testDays).map(_.driver)).toMap
    val days = history(Pipeline.zones.head).map(x => day(x.time)).distinct.filter(_.isBefore(today)).takeRight(s.testDays)
    // Weather-based predictions per country and day, computed once and shared by all Pipeline.zones
    val hourly: Map[LocalDate, Map[Zone, Either[String, Map[Instant, Components]]]] =
      days.map(d => d -> Pipeline.zones.map(z => z -> models(z).predict(d, s.trainDays)).toMap).toMap
    val predicted: Map[LocalDate, Map[Zone, Either[String, Map[Instant, Double]]]] =
      hourly.map((d, m) => d -> m.map((z, h) => z -> h.map(WeatherModel.residualBySlot(d, _))))
    // LEAR: one model per zone, trained on real fundamentals of days before each forecast day
    val realExo = Lear.actualExo(history)
    val learModels = Pipeline.zones.map(z => z -> Lear.Model(z, history, realExo)).toMap
    // Days are independent, so they run in parallel (each day also fits its 96 models in parallel)
    val learByDay: Map[LocalDate, Map[Zone, Option[List[PricePoint]]]] = parallel(days) { d =>
      val ok = hourly(d).collect { case (z, Right(h)) => z -> h }
      val exo = Lear.forecastExo(ok)
      // LEAR reads the regional residual load, so it needs every zone's weather forecast
      val complete = ok.size == Pipeline.zones.size
      d -> Pipeline.zones.map { z =>
        z -> Option.when(complete)(learModels(z).forecast(d, exo.getOrElse(z, Map.empty)).toOption).flatten
      }.toMap
    }.toMap

    val perZone = Pipeline.zones.map { zone =>
      val perfectLoad = drivers(zone).map(dr => Fundamentals.samples(zone, dr, history).map(x => x.time -> x.driverMw).toMap)
      // Pass 1: each method's forecast for each day, and its score at the real prices
      val replay = days.flatMap { d =>
        Pipeline.realPrices(zone, d, history).map { real =>
          val naive = Forecast.naive(zone, d, history).toOption
          val fromWeather = Pipeline.viaDriver(zone, d, drivers(zone), predicted(d), history, s.trainDays).toOption
          val perfect = (drivers(zone), perfectLoad).tupled.flatMap { (driver, realLoad) =>
            Forecast.fundamental(zone, d, driver, history, realLoad, s.trainDays).toOption
          }
          val lear = learByDay(d)(zone)
          val forecasts = List(
            Forecast.Naive       -> naive,
            Forecast.FromWeather -> fromWeather,
            Lear.Name            -> lear,
            PerfectWeather       -> perfect
          ).collect { case (method, Some(f)) => method -> f }
          (d, real.map(p => p.time -> p.eurPerMwh).toMap, forecasts)
        }
      }
      val base = replay.flatMap { (d, prices, forecasts) =>
        forecasts.flatMap((method, f) => TrackRecord.scoreDay(zone, method, d, f, prices, s.battery))
      }
      // Pass 2: the mix, weighted only by the track record of days before the one it forecasts
      val mixed = replay.flatMap { (d, prices, forecasts) =>
        Combine.mix(Combine.inputsOf(forecasts.map((m, f) => m -> Right(f))), Combine.weights(base, zone, d)).toOption
          .flatMap(TrackRecord.scoreDay(zone, Combine.Mix, d, _, prices, s.battery))
      }
      val extra = if research then ProfitMix.scores(zone, replay, s.battery) ++ ShapeMix.scores(zone, replay, s.battery) else Nil
      (base ++ mixed ++ extra, zone -> ShapeMix.errorsOf(replay))
    }
    val scores = perZone.flatMap(_._1)

    val accuracy = Pipeline.zones.flatMap { zone =>
      val pairs = days.flatMap(d => models(zone).check(d, s.trainDays))
      Option.when(pairs.nonEmpty) {
        def mae(f: Components => Double) = Fundamentals.mean(pairs.map((p, a) => math.abs(f(p) - f(a))))
        WeatherAccuracy(zone, pairs.size, Fundamentals.mean(pairs.map(_._2.load)),
          mae(_.load), mae(_.solar), mae(c => c.windOnshore + c.windOffshore), mae(_.residual))
      }
    }
    BacktestResult(scores, accuracy, perZone.map(_._2).toMap)

  // f over every item on all cores; results in the same order as the input
  def parallel[A, B](items: List[A])(f: A => B): List[B] =
    val in = items.toVector
    java.util.stream.IntStream.range(0, in.size).parallel().mapToObj(i => f(in(i)).asInstanceOf[AnyRef])
      .toArray.toList.map(_.asInstanceOf[B])
