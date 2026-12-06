package power

import cats.effect.IO
import cats.syntax.all.*
import sttp.client4.quick.*
import sttp.model.Uri

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.time.YearMonth
import scala.util.Try

// MARKET SIGNALS: slow-moving context around the power market, kept apart from
// everything else (own module, own folder data/market/). Shown in the report,
// not used by the forecasts until it's shown to help.
//
//   Gas: gas plants usually set the price, so gas cost sets the level of the
//        merit-order curve. Same residual load + dearer gas = dearer power.
//   Installed capacity: how fast wind, solar and batteries are being built.
//        More solar = cheaper middays; more batteries = smaller day/night spreads.

final case class GasPrice(month: YearMonth, usdPerMmbtu: Double)
final case class Capacity(month: YearMonth, source: String, gw: Double)
final case class Signals(gas: List[GasPrice], capacityDE: List[Capacity])

object MarketSignals:

  // IMF global price of natural gas, Europe, monthly (published with ~2 months delay), via FRED's
  // official API. Needs a free key: register at fred.stlouisfed.org, then before running:
  //   export FRED_API_KEY=your_key
  val GasSeries = "PNGASEUUSDM"
  def gasUrl(key: String) =
    s"https://api.stlouisfed.org/fred/series/observations?series_id=$GasSeries&api_key=$key&file_type=json"
  // Installed capacity per technology, monthly. Energy-Charts publishes this monthly for Germany only.
  val CapacityUrl = "https://api.energy-charts.info/installed_power?country=de&time_step=monthly"

  // Pure: FRED JSON -> monthly prices ("." marks a missing month)
  def parseGas(body: String): Either[String, List[GasPrice]] =
    Try {
      ujson.read(body)("observations").arr.toList.flatMap { o =>
        val v = o("value").str
        Option.when(v != ".")(GasPrice(YearMonth.from(java.time.LocalDate.parse(o("date").str)), v.toDouble))
      }
    }.toEither.left.map(e => s"bad gas data: ${e.getMessage}")

  // Pure: Energy-Charts installed_power JSON -> capacity per month and source (months as "MM.YYYY")
  def parseCapacity(body: String): Either[String, List[Capacity]] =
    Try {
      val json = ujson.read(body)
      val months = json("time").arr.map { t =>
        val Array(m, y) = t.str.split("\\.")
        YearMonth.of(y.toInt, m.toInt)
      }
      json("production_types").arr.toList.flatMap { p =>
        months.zip(p("data").arr).collect { case (m, v) if !v.isNull => Capacity(m, p("name").str, v.num) }
      }
    }.toEither.left.map(e => s"bad capacity data: ${e.getMessage}")

  private def get(url: String): IO[Either[String, String]] =
    IO.blocking(quickRequest.get(Uri.unsafeParse(url)).send()).attempt.map {
      case Left(e) => Left(s"network problem (${e.getClass.getSimpleName})") // no URL: it may hold the API key
      case Right(r) if !r.code.isSuccess => Left(s"HTTP ${r.code.code}")
      case Right(r) => Right(r.body)
    }

  private def write(dir: Path, name: String, text: String): IO[Unit] =
    IO.blocking(SafeFile.locked(dir)(SafeFile.writeAtomic(dir.resolve(name), text)))

  // Download both series and replace the files (each download is the full history)
  def update(dir: Path): IO[String] =
    for
      key <- IO(sys.env.get("FRED_API_KEY").filter(_.nonEmpty))
      gas <- key.fold(IO.pure(Left("off: set FRED_API_KEY (free at fred.stlouisfed.org) to enable")))(k => get(gasUrl(k)).map(_.flatMap(parseGas)))
      cap <- get(CapacityUrl).map(_.flatMap(parseCapacity))
      _   <- gas.traverse_(g => write(dir, "gas_eu_monthly.csv", toCsv("month,usd_per_mmbtu", g.map(x => s"${x.month},${x.usdPerMmbtu}"))))
      _   <- cap.traverse_(c => write(dir, "installed_DE.csv", toCsv("month,source,gw", c.map(x => s"${x.month},${x.source},${x.gw}"))))
    yield List(gas.fold(e => if e.startsWith("off") then s"gas $e" else s"gas ERROR $e", g => s"gas ok (${g.size} months)"),
               cap.fold(e => s"capacity ERROR $e", c => "capacity ok")).mkString(", ")

  private def toCsv(header: String, lines: List[String]) = (header :: lines).mkString("", "\n", "\n")

  // What's on disk (empty lists if never downloaded)
  def load(dir: Path): IO[Either[String, Signals]] =
    IO.blocking {
      def read(name: String): List[Array[String]] =
        val f = dir.resolve(name)
        if Files.exists(f) then Files.readString(f, UTF_8).linesIterator.drop(1).filter(_.nonEmpty).map(_.split(",", -1)).toList
        else Nil
      Try {
        Signals(
          read("gas_eu_monthly.csv").map(f => GasPrice(YearMonth.parse(f(0)), f(1).toDouble)),
          read("installed_DE.csv").map(f => Capacity(YearMonth.parse(f(0)), f(1), f(2).toDouble))
        )
      }.toEither.left.map(e => s"market data unreadable: ${e.getMessage}")
    }
