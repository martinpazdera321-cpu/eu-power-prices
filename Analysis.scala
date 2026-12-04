package power

// Pure functions only: no network, no printing. Same input -> same output.
object Analysis:

  // foldLeft walks the list once, carrying (sum, count) along the way
  def average(points: List[PricePoint]): Double =
    val (sum, count) = points.foldLeft((0.0, 0)) { case ((s, c), p) =>
      (s + p.eurPerMwh, c + 1)
    }
    if count == 0 then 0.0 else sum / count

  // Cheapest continuous block of `hours` hours (e.g. when to charge a battery).
  // Works for 15-minute and hourly data by measuring the slot length.
  def cheapestWindow(points: List[PricePoint], hours: Int): Option[Window] =
    points match
      case first :: second :: _ =>
        val slotSeconds = second.time.getEpochSecond - first.time.getEpochSecond
        val slotsPerWindow = (hours * 3600 / slotSeconds).toInt
        points
          .sliding(slotsPerWindow)
          .filter(_.size == slotsPerWindow)
          .map(w => Window(w.head.time, w.last.time.plusSeconds(slotSeconds), average(w)))
          .minByOption(_.avgPrice)
      case _ => None

  // Points are never empty here: Api.parse already turned empty data into NoData
  def summarize(points: List[PricePoint]): Stats =
    Stats(
      avg = average(points),
      min = points.minBy(_.eurPerMwh),
      max = points.maxBy(_.eurPerMwh),
      negativeCount = points.count(_.eurPerMwh < 0),
      cheapestWindow = cheapestWindow(points, hours = 3)
    )
