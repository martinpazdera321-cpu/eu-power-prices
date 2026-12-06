package power

import java.time.LocalDate

// SELECTION: which forecast method the battery follows in each zone (moved out of Pipeline.scala;
// Pipeline exports everything here, so `Pipeline.choose` etc. still work).
// The method the battery follows in a zone, and why
final case class Choice(method: Method, reason: String)

object Selection:
  import Backtest.PerfectWeather

  // Days of backtest used each morning to decide which method each zone trusts
  val RankDays = 30

  // Methods per zone by battery capture, best first (the perfect-weather ceiling is not a real method)
  def rank(scores: List[DayScore]): Map[Zone, List[(Method, Double)]] =
    TrackRecord.summarize(scores.filter(_.method != PerfectWeather))
      .groupBy(_.zone)
      .view.mapValues(_.flatMap(s => s.capture.map(s.method -> _)).sortBy(-_._2))
      .toMap

  // ---- Which method the battery follows ----
  //
  // The mix, unless another method has beaten it on battery profit FOR REAL over the recent
  // days (Diebold-Mariano, p < 0.05). Simply taking the highest recent capture switches
  // strategy on differences that are often just luck; this needs evidence to switch.
  val Default = Combine.Mix

  def choose(scores: List[DayScore], zone: Zone): Option[Choice] =
    val here = scores.filter(_.zone == zone)
    Option.when(here.exists(_.method == Default)) {
      val challengers = here.map(_.method).distinct.filterNot(m => m == Default || m == PerfectWeather)
        .flatMap(m => Significance.compare(scores, zone, m, Default, Measure.Profit))
        .filter(c => c.significant && c.meanEdge > 0)
      challengers.maxByOption(_.meanEdge) match
        case Some(c) => Choice(c.better, f"beats the ${Default} on profit for real (+${c.meanEdge}%.1f €/day, p ${c.pValue}%.3f)")
        case None    => Choice(Default, "the default: no method beat it on profit for real over the recent days")
    }

  // Walk-forward check of a selection rule: on each day, the rule sees only the scores of the
  // `lookback` days before it, picks a method, and the battery earns what that method earned.
  final case class RuleResult(zone: Zone, rule: String, earned: Map[LocalDate, Double])

  val Rules: List[(String, (List[DayScore], Zone) => Option[Method])] = List(
    "highest recent capture" -> ((prior, z) => rank(prior).get(z).flatMap(_.headOption).map(_._1)),
    s"$Default unless beaten for real" -> ((prior, z) => choose(prior, z).map(_.method))
  )

  def judgeRules(scores: List[DayScore], lookback: Int = RankDays, minDays: Int = 10): List[RuleResult] =
    for
      zone <- Pipeline.zones
      (name, rule) <- Rules
    yield
      val here = scores.filter(s => s.zone == zone && s.method != PerfectWeather)
      val byKey = here.map(s => (s.method, s.day) -> s.earned).toMap
      val days = here.map(_.day).distinct.sortBy(_.toEpochDay)
      val earned = days.flatMap { d =>
        val prior = here.filter(s => s.day.isBefore(d) && !s.day.isBefore(d.minusDays(lookback)))
        Option.when(prior.map(_.day).distinct.size >= minDays)(rule(prior, zone)).flatten
          .flatMap(m => byKey.get((m, d))).map(d -> _)
      }
      RuleResult(zone, name, earned.toMap)
