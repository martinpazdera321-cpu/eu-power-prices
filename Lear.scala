package power

import java.time.{DayOfWeek, Instant, LocalDate}
import java.time.temporal.ChronoUnit.HOURS

// LEAR: the LASSO-Estimated AutoRegressive model, the standard benchmark in day-ahead
// electricity price forecasting (Uniejewski, Nowotarski & Weron 2016; Lago, Marcjasz,
// De Schutter & Weron 2021, "Forecasting day-ahead electricity prices: a review of
// state-of-the-art algorithms, best practices and an open-access benchmark").
// New methods in the research literature are expected to beat it; most don't.
//
// How it works:
//   1. One linear model per quarter-hour of the day (96 models): 08:00 behaves differently
//      from 03:00, so each delivery slot gets its own coefficients.
//   2. Inputs (~45): the same slot 1, 2, 3 and 7 days ago, yesterday's whole price shape
//      (24 hourly averages), yesterday's last price, tomorrow's load / solar / wind /
//      residual load for the slot and for the region, and the day of the week.
//   3. LASSO keeps only the inputs that help: it shrinks the rest to exactly zero.
//      How hard it shrinks is chosen by the AIC (fit vs number of inputs used).
//   4. Prices are squashed first with asinh((p - median) / MAD): spikes and negative
//      prices stop dominating the fit (Uniejewski, Weron & Ziel 2018). Undone afterwards.
//   5. Fitted on three training windows (56, 182, 364 days) and averaged: short windows
//      follow new regimes, long ones are stable (Marcjasz, Serafin & Weron 2018).
//
// No lookahead: a forecast for day d is fitted only on days up to d-2 (at 10:30 on d-1,
// day d-1's own load and generation are not fully known yet), uses prices up to d-1
// (fixed by the previous day's auction), and for day d itself only the weather-based
// forecasts of load, solar and wind, never their real values.
object Lear:
  import Fundamentals.{Market, mean, median}

  val Name = Method.Lear
  val Windows: List[Int] = List(56, 182, 364)
  val PathLength = 30          // penalties tried, from "nothing in" to almost plain least squares
  val MinShare = 0.8           // a window needs at least 80% of its days usable
  // Smoothing of the finished curve (see `smooth`): chosen on validation days that the
  // 90-day backtest never sees (`scala run . -- lear-tune`), then fixed here.
  // Validation Jul 16 - Sep 6 2026: 9 quarters (about +-1 hour) earned most in all four zones;
  // 3, 5, 13, 17 and 25 quarters, hourly blocks and no smoothing all earned less.
  val Smoothing: Smooth = Smooth.Moving(9)

  // The 96 quarter-hour models are fitted separately, so neighbouring quarters wobble
  // against each other. The battery reads those wobbles as price moves and trades on them.
  // Smoothing averages each quarter with its neighbours on the same day (no other data used).
  enum Smooth(val label: String):
    case None extends Smooth("none")
    case Moving(width: Int) extends Smooth(s"moving average of $width quarters")
    case Hourly extends Smooth("hourly average (each hour's four quarters)")

  def smooth(ps: List[PricePoint], how: Smooth): List[PricePoint] =
    val v = ps.map(_.eurPerMwh).toVector
    how match
      case Smooth.None => ps
      case Smooth.Moving(w) =>
        val half = w / 2
        ps.zipWithIndex.map { (p, i) =>
          val win = v.slice(math.max(0, i - half), math.min(v.size, i + half + 1))
          p.copy(eurPerMwh = win.sum / win.size)
        }
      case Smooth.Hourly =>
        val byHour = ps.groupBy(_.time.truncatedTo(HOURS)).view.mapValues(xs => mean(xs.map(_.eurPerMwh))).toMap
        ps.map(p => p.copy(eurPerMwh = byHour(p.time.truncatedTo(HOURS))))

  // Fundamentals for one hour in one zone: real ones for training, forecast ones for tomorrow
  final case class Exo(load: Double, solar: Double, wind: Double, residual: Double, regional: Double)

  // Real hourly fundamentals from history (regional = sum of the four countries' residual load)
  def actualExo(history: Map[Zone, List[Slot]]): Map[Zone, Map[Instant, Exo]] =
    val per = history.map { (z, slots) =>
      z -> (
        WeatherModel.hourly(slots, _.loadMw),
        WeatherModel.hourly(slots, _.solarMw),
        WeatherModel.hourly(slots, s => for on <- s.windOnshoreMw yield on + s.windOffshoreMw.getOrElse(0.0)),
        WeatherModel.hourly(slots, _.residualLoadMw)
      )
    }
    val regional = sumOver(per.values.map(_._4).toList)
    per.map { case (z, (l, s, w, r)) =>
      z -> r.keySet.flatMap { h =>
        for lv <- l.get(h); sv <- s.get(h); wv <- w.get(h); rg <- regional.get(h) yield h -> Exo(lv, sv, wv, r(h), rg)
      }.toMap
    }

  // Forecast hourly fundamentals for one day, from the weather model's predictions per country
  def forecastExo(predicted: Map[Zone, Map[Instant, Components]]): Map[Zone, Map[Instant, Exo]] =
    val regional = sumOver(predicted.values.map(_.view.mapValues(_.residual).toMap).toList)
    predicted.map { (z, hours) =>
      z -> hours.flatMap { (h, c) =>
        regional.get(h).map(rg => h -> Exo(c.load, c.solar, c.windOnshore + c.windOffshore, c.residual, rg))
      }
    }

  private def sumOver(maps: List[Map[Instant, Double]]): Map[Instant, Double] =
    if maps.size < Zone.values.length then Map.empty
    else maps.head.keySet.filter(h => maps.forall(_.contains(h))).map(h => h -> maps.map(_(h)).sum).toMap

  // Quarter-hour of the day, 0..95, by the local clock
  def quarter(t: Instant): Int =
    val l = t.atZone(Market)
    l.getHour * 4 + l.getMinute / 15

  // ---- features ----

  val PriceLags = List(1, 2, 3, 7)
  val NPrice = PriceLags.size + 24 + 1    // price-type inputs: share the price transform
  val NExo = 7                            // fundamentals for the slot and the day
  val NDow = 6                            // Monday..Saturday switches (Sunday is the baseline)
  val NFeatures = NPrice + NExo + NDow

  // Inputs for slot t of day d, or None if anything is missing.
  // `prices` holds every known price; `exo` holds the fundamentals to use for day d.
  def features(
      t: Instant,
      d: LocalDate,
      prices: Map[Instant, Double],
      exo: Map[Instant, Exo],
      dayExo: Option[(Double, Double)]
  ): Option[Array[Double]] =
    val local = t.atZone(Market)
    val lags = PriceLags.map(k => prices.get(local.minusDays(k).toInstant))
    val yesterday = d.minusDays(1)
    val hourly = (0 until 24).map { h =>
      val start = yesterday.atTime(h, 0).atZone(Market).toInstant
      val qs = (0 until 4).map(i => prices.get(start.plusSeconds(900L * i)))
      Option.when(qs.forall(_.isDefined))(mean(qs.flatten))
    }
    val last = prices.get(d.atStartOfDay(Market).toInstant.minusSeconds(900))
    for
      ps <- (lags ++ hourly :+ last).foldRight(Option(List.empty[Double]))((o, acc) => for v <- o; a <- acc yield v :: a)
      e <- exo.get(t.truncatedTo(HOURS))
      (dayRes, dayReg) <- dayExo
    yield
      val dow = Array.fill(NDow)(0.0)
      val wd = local.getDayOfWeek
      if wd != DayOfWeek.SUNDAY then dow(wd.getValue - 1) = 1.0
      ps.toArray ++ Array(e.load, e.solar, e.wind, e.residual, e.regional, dayRes, dayReg) ++ dow

  // Day-level fundamentals: average residual load of the zone and the region over day d
  def dayLevel(d: LocalDate, exo: Map[Instant, Exo]): Option[(Double, Double)] =
    val hours = Forecast.slotsOf(d).map(_.truncatedTo(HOURS)).distinct
    val es = hours.flatMap(exo.get)
    Option.when(es.size == hours.size)((mean(es.map(_.residual)), mean(es.map(_.regional))))

  // ---- the model for one zone ----

  final class Model(zone: Zone, history: Map[Zone, List[Slot]], actual: Map[Zone, Map[Instant, Exo]]):
    val prices: Map[Instant, Double] = history.getOrElse(zone, Nil).flatMap(s => s.price.map(s.time -> _)).toMap
    private val exo = actual.getOrElse(zone, Map.empty)

    // Training rows of one past day, per quarter-hour: (inputs, real price). Cached.
    private val cache = scala.collection.concurrent.TrieMap.empty[LocalDate, Map[Int, List[(Array[Double], Double)]]]
    def rows(e: LocalDate): Map[Int, List[(Array[Double], Double)]] =
      cache.getOrElseUpdate(e, {
        val dl = dayLevel(e, exo)
        Forecast.slotsOf(e).flatMap { t =>
          for y <- prices.get(t); x <- features(t, e, prices, exo, dl) yield quarter(t) -> (x, y)
        }.groupMap(_._1)(_._2)
      })

    // Forecast for day d given the forecast fundamentals for d
    def forecast(d: LocalDate, tomorrow: Map[Instant, Exo], how: Smooth = Smoothing): Either[String, List[PricePoint]] =
      raw(d, tomorrow).map(smooth(_, how))

    def raw(d: LocalDate, tomorrow: Map[Instant, Exo]): Either[String, List[PricePoint]] =
      val slots = Forecast.slotsOf(d)
      val dl = dayLevel(d, tomorrow)
      val inputs = slots.map(t => t -> features(t, d, prices, tomorrow, dl))
      inputs.collectFirst { case (t, None) => t } match
        case Some(t) => Left(s"${zone.code}: inputs for $d missing (prices of the last week, or the fundamentals forecast at ${t.atZone(Market).toLocalTime})")
        case None =>
          val windows = Windows.flatMap { w =>
            val days = (2 to w + 1).map(k => d.minusDays(k)).toList
            val byDay = days.map(rows)
            Option.when(byDay.count(_.nonEmpty) >= w * MinShare)(byDay)
          }
          if windows.isEmpty then Left(s"${zone.code}: not enough history for LEAR (needs ${(Windows.min * MinShare).toInt}+ complete days)")
          else
            val wanted = inputs.map((t, x) => (t, quarter(t), x.get)).toVector
            // 96 quarter-hours x 3 windows, fitted in parallel on all cores
            val perQuarter = java.util.stream.IntStream.range(0, 96).parallel().mapToObj { q =>
              q -> windows.flatMap { byDay =>
                val data = byDay.flatMap(_.getOrElse(q, Nil)).toVector
                Fit.lasso(data.map(_._1), data.map(_._2))
              }
            }.toArray.toVector.map(_.asInstanceOf[(Int, List[Fit])]).toMap
            wanted.foldLeft(Right(Nil): Either[String, List[PricePoint]]) {
              case (Right(acc), (t, q, x)) =>
                perQuarter.getOrElse(q, Nil) match
                  case Nil  => Left(s"${zone.code}: could not fit the model for ${t.atZone(Market).toLocalTime}")
                  case fits => Right(PricePoint(t, mean(fits.map(_.predict(x)))) :: acc)
              case (err, _) => err
            }.map(_.reverse)

  // ---- one fitted LASSO regression, with its input transforms ----

  // asinh((v - median) / MAD): the "variance-stabilising" transform (MAD scaled to match a std)
  final case class Squash(med: Double, mad: Double):
    def apply(v: Double): Double = asinh((v - med) / mad)
    def undo(z: Double): Double = math.sinh(z) * mad + med

  object Squash:
    def of(xs: Seq[Double]): Squash =
      val m = median(xs)
      val mad = 1.4826 * median(xs.map(x => math.abs(x - m)))
      Squash(m, if mad > 1e-6 then mad else math.max(1e-6, math.sqrt(xs.map(x => (x - m) * (x - m)).sum / xs.size)))

  def asinh(x: Double): Double = math.log(x + math.sqrt(x * x + 1))

  final case class Fit(price: Squash, exo: Vector[Squash], center: Array[Double], scale: Array[Double], yMean: Double, beta: Array[Double]):
    def transform(x: Array[Double]): Array[Double] =
      Array.tabulate(x.length) { j =>
        val v = if j < NPrice then price(x(j)) else if j < NPrice + NExo then exo(j - NPrice)(x(j)) else x(j)
        (v - center(j)) / scale(j)
      }
    def predict(x: Array[Double]): Double =
      val z = transform(x)
      var s = yMean
      var j = 0
      while j < z.length do
        s += beta(j) * z(j)
        j += 1
      price.undo(s)
    def used: Int = beta.count(_ != 0.0)

  object Fit:
    // Fits the LASSO path on (inputs, prices) and keeps the penalty with the lowest AIC
    def lasso(x: Vector[Array[Double]], y: Vector[Double]): Option[Fit] =
      val n = x.size
      Option.when(n >= 20) {
        val price = Squash.of(y)
        val exo = Vector.tabulate(NExo)(k => Squash.of(x.map(_(NPrice + k))))
        val raw = Fit(price, exo, Array.fill(NFeatures)(0.0), Array.fill(NFeatures)(1.0), 0.0, Array.empty)
        val zx = x.map(raw.transform)
        val zy = y.map(price(_))
        val center = Array.tabulate(NFeatures)(j => zx.map(_(j)).sum / n)
        val scale = Array.tabulate(NFeatures) { j =>
          val sd = math.sqrt(zx.map(r => (r(j) - center(j)) * (r(j) - center(j))).sum / n)
          if sd > 1e-9 then sd else 1.0
        }
        val xs = zx.map(r => Array.tabulate(NFeatures)(j => (r(j) - center(j)) / scale(j)))
        val yMean = zy.sum / n
        val yc = zy.map(_ - yMean).toArray
        val beta = Lasso.bestByAic(xs.toArray, yc)
        Fit(price, exo, center, scale, yMean, beta)
      }

// LASSO by coordinate descent on the Gram matrix, warm-started along a path of penalties.
//   minimise  (1/2n)·|y - X·b|²  +  λ·Σ|b_j|      (X standardised, y centred)
// Each step solves for one coefficient with the others fixed; the |b| penalty makes small
// ones exactly zero. The path goes from λ_max (all zero) down to λ_max/1000.
object Lasso:

  def softThreshold(z: Double, g: Double): Double =
    if z > g then z - g else if z < -g then z + g else 0.0

  // Coefficients for every penalty on the path, largest penalty first
  def path(x: Array[Array[Double]], y: Array[Double], steps: Int = Lear.PathLength, ratio: Double = 1e-3): List[(Double, Array[Double])] =
    val n = x.length
    val p = if n == 0 then 0 else x(0).length
    val g = Array.ofDim[Double](p, p)
    val c = Array.ofDim[Double](p)
    var i = 0
    while i < n do
      val r = x(i)
      var a = 0
      while a < p do
        val ra = r(a)
        if ra != 0.0 then
          c(a) += ra * y(i)
          var b = a
          while b < p do
            g(a)(b) += ra * r(b)
            b += 1
        a += 1
      i += 1
    for a <- 0 until p; b <- a until p do
      g(a)(b) /= n
      g(b)(a) = g(a)(b)
    for a <- 0 until p do c(a) /= n
    val lmax = c.map(math.abs).maxOption.getOrElse(0.0)
    val beta = Array.ofDim[Double](p)
    val grad = c.clone() // c - G·beta, kept up to date
    (0 until steps).toList.map { k =>
      val lambda = lmax * math.pow(ratio, k.toDouble / (steps - 1))
      var sweep = 0
      var maxChange = Double.MaxValue
      while sweep < 1000 && maxChange > 1e-7 do
        maxChange = 0.0
        var j = 0
        while j < p do
          // G is symmetric, so column j equals row j: reading the row walks memory in
          // order (much faster than jumping between rows) and gives the same numbers.
          val gj = g(j)
          val gjj = gj(j)
          if gjj > 0 then
            val old = beta(j)
            val nb = softThreshold(grad(j) + gjj * old, lambda) / gjj
            if nb != old then
              val delta = nb - old
              beta(j) = nb
              var m = 0
              while m < p do
                grad(m) -= gj(m) * delta
                m += 1
              maxChange = math.max(maxChange, math.abs(delta))
          j += 1
        sweep += 1
      lambda -> beta.clone()
    }

  // Residual sum of squares / n for coefficients b
  def mse(x: Array[Array[Double]], y: Array[Double], b: Array[Double]): Double =
    var s = 0.0
    var i = 0
    while i < x.length do
      var f = 0.0
      var j = 0
      while j < b.length do
        f += x(i)(j) * b(j)
        j += 1
      s += (y(i) - f) * (y(i) - f)
      i += 1
    s / x.length

  // The path's coefficients with the lowest AIC:  n·ln(RSS/n) + 2·(inputs used)
  def bestByAic(x: Array[Array[Double]], y: Array[Double]): Array[Double] =
    val n = x.length
    path(x, y).minBy { (_, b) => n * math.log(math.max(mse(x, y, b), 1e-12)) + 2 * b.count(_ != 0.0) }._2
