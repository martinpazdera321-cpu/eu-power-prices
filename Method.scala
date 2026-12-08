package power

// The forecast methods, as a type instead of loose strings: a typo is now a compile error,
// not a method that silently never matches. `label` is the name shown in reports and
// stored in data/forecasts.csv (so files written before this change still read back).
enum Method(val label: String):
  case Naive extends Method("naive")                                  // yesterday's prices again
  case FromWeather extends Method("weather")                          // merit-order curve x residual load from our weather model
  case Official extends Method("official")                            // the same curve x the grid operators' forecasts
  case Lear extends Method("lear")                                    // LASSO regression per quarter-hour
  case Mix extends Method("mix")                                      // weighted average of the others
  case ProfitMix extends Method("mix-profit")                         // the same, weights chosen for battery profit (research)
  case ShapeMix extends Method("mix-shape")                           // the same, weights from the error on the day's shape (research)
  case PerfectWeather extends Method("fundamental, perfect weather")  // the curve with the REAL residual load (a ceiling, not a method)

  override def toString: String = label
  // Hash like the label, so maps keyed by method keep the exact same order as before
  override def hashCode: Int = label.hashCode

object Method:
  def parse(text: String): Either[String, Method] =
    values.find(_.label == text).toRight(s"unknown method '$text'")

  // Alphabetical by label, as the reports have always been sorted
  given Ordering[Method] = Ordering.by(_.label)

// What a comparison between two methods looks at
enum Measure(val label: String):
  case Profit extends Measure("profit") // € of battery profit per day
  case Error extends Measure("error")   // average price error, €/MWh per slot

  override def toString: String = label
