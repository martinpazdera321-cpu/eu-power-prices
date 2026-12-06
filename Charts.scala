package power

import java.util.Locale

// Small SVG chart kit for the dashboard. Everything is drawn here as plain text (SVG),
// so the page works offline with no chart library. Hover is added by a little
// JavaScript in Dashboard, which reads the JSON each chart carries next to its SVG.
//
// Rules followed (from the dataviz guide): one y-axis only, 2px lines, quiet 1px gridlines,
// colour follows the method everywhere (never its rank), text in text colours, a legend
// plus direct labels at the line ends, and a table view for every chart.
object Charts:

  // One line: its name, its colour slot (0 = primary ink, 1..4 = the categorical slots)
  // and one value per x position (None = gap in the line)
  final case class Series(name: String, slot: Int, values: Vector[Option[Double]])

  // A stretch of x positions [from, to) on the battery-plan strip under the chart
  final case class Band(from: Int, to: Int, sell: Boolean)

  final case class LineChart(
      id: String,
      labels: Vector[String],   // one per x position, shown in the tooltip and table
      ticks: Vector[Int],       // x positions that get an axis label
      series: List[Series],
      unit: String,
      bands: List[Band] = Nil
  )

  // A cloud of points with a fitted curve through it
  final case class Scatter(
      id: String,
      points: Vector[(Double, Double, String)], // x, y, label
      curve: Vector[(Double, Double)],
      xName: String,
      xUnit: String,
      yUnit: String
  )

  def color(slot: Int): String = if slot == 0 then "var(--ink)" else s"var(--s$slot)"

  // Numbers inside SVG and JSON always use a dot, whatever the computer's language
  def num(d: Double): String = String.format(Locale.ROOT, "%.1f", d)

  def esc(s: String): String =
    s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;").replace("\"", "&quot;")

  // Round axis steps (1, 2, 2.5, 5 x 10^k) covering lo..hi with about `count` steps
  def ticks(lo: Double, hi: Double, count: Int = 5): Vector[Double] =
    val (a, b) = if hi > lo then (lo, hi) else (lo - 1, lo + 1)
    val raw = (b - a) / count
    val mag = math.pow(10, math.floor(math.log10(raw)))
    val step = Seq(1.0, 2.0, 2.5, 5.0, 10.0).map(_ * mag).find(_ >= raw).getOrElse(10 * mag)
    val start = math.floor(a / step) * step
    val end = math.ceil(b / step) * step
    Iterator.iterate(start)(_ + step).takeWhile(_ <= end + step / 2).toVector

  private def tickLabel(v: Double): String =
    if math.abs(v) >= 1000 then String.format(Locale.ROOT, "%,.0f", v)
    else if v == math.rint(v) then String.format(Locale.ROOT, "%.0f", v)
    else String.format(Locale.ROOT, "%.1f", v)

  // Geometry shared by all charts
  private val W = 640.0
  private val L = 52.0   // room for y labels
  private val R = 96.0   // room for direct labels at the line ends
  private val T = 26.0   // room for the unit label above the plot
  private val PH = 210.0 // plot height
  private val PW = W - L - R

  private def yAxis(tk: Vector[Double], y: Double => Double, unit: String): String =
    val grid = tk.map { v =>
      s"""<line class="grid" x1="$L" x2="${num(L + PW)}" y1="${num(y(v))}" y2="${num(y(v))}"/>""" +
        s"""<text x="${num(L - 6)}" y="${num(y(v) + 4)}" text-anchor="end">${tickLabel(v)}</text>"""
    }.mkString
    val zero = Option.when(tk.head < 0 && tk.last > 0)(
      s"""<line class="axis" x1="$L" x2="${num(L + PW)}" y1="${num(y(0))}" y2="${num(y(0))}"/>"""
    ).getOrElse("")
    grid + zero + s"""<text x="0" y="${num(T - 14)}">${esc(unit)}</text>"""

  // Labels at the right end of each line, pushed apart so they never overlap
  private def directLabels(ends: List[(Series, Double)]): String =
    val placed = ends.sortBy(_._2).foldLeft(Vector.empty[(Series, Double)]) { (acc, e) =>
      acc :+ (e._1 -> acc.lastOption.fold(e._2)(p => math.max(e._2, p._2 + 13)))
    }
    placed.map { (s, yy) =>
      val x = L + PW + 8
      s"""<line x1="${num(x)}" x2="${num(x + 10)}" y1="${num(yy)}" y2="${num(yy)}" style="stroke:${color(s.slot)}" stroke-width="2"/>""" +
        s"""<text class="direct" x="${num(x + 14)}" y="${num(yy + 4)}">${esc(s.name)}</text>"""
    }.mkString

  def line(c: LineChart): String =
    val n = c.labels.size
    val all = c.series.flatMap(_.values.flatten)
    val tk = ticks(all.minOption.getOrElse(0.0), all.maxOption.getOrElse(1.0))
    val (y0, y1) = (tk.head, tk.last)
    val step = if n <= 1 then 0.0 else PW / (n - 1)
    def x(i: Int) = L + i * step
    def y(v: Double) = T + PH - (v - y0) / (y1 - y0) * PH
    val trackY = T + PH + 28
    val height = if c.bands.nonEmpty then trackY + 20 else T + PH + 26

    def path(vs: Vector[Option[Double]]): String =
      vs.zipWithIndex.foldLeft((new StringBuilder, false)) {
        case ((sb, pen), (Some(v), i)) => (sb ++= (if pen then "L" else "M") ++= s"${num(x(i))},${num(y(v))}", true)
        case ((sb, _), (None, _))      => (sb, false)
      }._1.toString

    val xLabels = c.ticks.map(i => s"""<text x="${num(x(i))}" y="${num(T + PH + 16)}" text-anchor="middle">${esc(c.labels(i))}</text>""").mkString
    val lines = c.series.map(s => s"""<path d="${path(s.values)}" fill="none" style="stroke:${color(s.slot)}" stroke-width="2" stroke-linejoin="round" stroke-linecap="round"/>""").mkString
    val ends = c.series.flatMap(s => s.values.zipWithIndex.reverse.collectFirst { case (Some(v), _) => s -> y(v) })
    val bands = c.bands.map { b =>
      val bx = x(b.from) - step / 2
      val bw = math.max(2.0, (b.to - b.from) * step)
      val cls = if b.sell then "sell" else "charge"
      val text = Option.when(bw > 34)(s"""<text class="$cls-label" x="${num(bx + bw / 2)}" y="${num(trackY + 11)}" text-anchor="middle">$cls</text>""").getOrElse("")
      s"""<rect class="$cls" x="${num(bx)}" y="${num(trackY)}" width="${num(bw)}" height="15" rx="3"/>$text"""
    }.mkString
    val track = Option.when(c.bands.nonEmpty)(
      s"""<text x="${num(L - 6)}" y="${num(trackY + 11)}" text-anchor="end">plan</text><line class="grid" x1="$L" x2="${num(L + PW)}" y1="${num(trackY + 7.5)}" y2="${num(trackY + 7.5)}"/>"""
    ).getOrElse("")

    val data = ujson.Obj(
      "kind" -> "line", "l" -> L, "t" -> T, "w" -> PW, "h" -> PH, "y0" -> y0, "y1" -> y1, "unit" -> c.unit,
      "labels" -> ujson.Arr.from(c.labels.map(ujson.Str(_))),
      "series" -> ujson.Arr.from(c.series.map(s => ujson.Obj(
        "name" -> s.name, "color" -> color(s.slot),
        "values" -> ujson.Arr.from(s.values.map(_.fold[ujson.Value](ujson.Null)(v => ujson.Num(math.rint(v * 100) / 100))))
      )))
    )
    s"""<div class="chart" id="${c.id}">
       |<svg viewBox="0 0 $W ${num(height)}" role="img" aria-label="${esc(c.series.map(_.name).mkString(", "))}">
       |${yAxis(tk, y, c.unit)}
       |<line class="axis" x1="$L" x2="${num(L + PW)}" y1="${num(T + PH)}" y2="${num(T + PH)}"/>
       |$xLabels$track$bands$lines${directLabels(ends)}
       |<line class="cross" x1="0" x2="0" y1="$T" y2="${num(T + PH)}" style="display:none"/><g class="dots"></g>
       |</svg>
       |<script type="application/json">${json(data)}</script>
       |</div>
       |${lineTable(c)}""".stripMargin

  def lineTable(c: LineChart): String =
    val head = c.series.map(s => s"<th>${esc(s.name)}</th>").mkString
    val rows = c.labels.indices.map { i =>
      s"<tr><td>${esc(c.labels(i))}</td>" + c.series.map(s => s"<td>${s.values(i).fold("")(num)}</td>").mkString + "</tr>"
    }.mkString
    s"""<details><summary>Show as table</summary><div class="scroll"><table><thead><tr><th></th>$head</tr></thead><tbody>$rows</tbody></table></div></details>"""

  def scatter(c: Scatter): String =
    val xs = c.points.map(_._1) ++ c.curve.map(_._1)
    val ys = c.points.map(_._2) ++ c.curve.map(_._2)
    val tx = ticks(xs.minOption.getOrElse(0.0), xs.maxOption.getOrElse(1.0))
    val ty = ticks(ys.minOption.getOrElse(0.0), ys.maxOption.getOrElse(1.0))
    def x(v: Double) = L + (v - tx.head) / (tx.last - tx.head) * PW
    def y(v: Double) = T + PH - (v - ty.head) / (ty.last - ty.head) * PH
    val xLabels = tx.map(v => s"""<text x="${num(x(v))}" y="${num(T + PH + 16)}" text-anchor="middle">${tickLabel(v)}</text>""").mkString
    val dots = c.points.map((a, b, _) => s"""<circle cx="${num(x(a))}" cy="${num(y(b))}" r="2.5"/>""").mkString
    val curve = c.curve.map((a, b) => s"${num(x(a))},${num(y(b))}").mkString("M", "L", "")
    val end = c.curve.lastOption.map((a, b) =>
      s"""<text class="direct" x="${num(x(a) + 8)}" y="${num(y(b) + 4)}">curve</text>""").getOrElse("")
    val data = ujson.Obj(
      "kind" -> "scatter", "l" -> L, "t" -> T, "w" -> PW, "h" -> PH, "color" -> color(1),
      "xName" -> c.xName, "xUnit" -> c.xUnit, "yUnit" -> c.yUnit,
      "px" -> ujson.Arr.from(c.points.map(p => ujson.Num(math.rint(x(p._1) * 10) / 10))),
      "py" -> ujson.Arr.from(c.points.map(p => ujson.Num(math.rint(y(p._2) * 10) / 10))),
      "xs" -> ujson.Arr.from(c.points.map(p => ujson.Num(math.rint(p._1 * 100) / 100))),
      "ys" -> ujson.Arr.from(c.points.map(p => ujson.Num(math.rint(p._2 * 100) / 100))),
      "labels" -> ujson.Arr.from(c.points.map(p => ujson.Str(p._3)))
    )
    val rows = c.curve.map((a, b) => s"<tr><td>${num(a)}</td><td>${num(b)}</td></tr>").mkString
    s"""<div class="chart" id="${c.id}">
       |<svg viewBox="0 0 $W ${num(T + PH + 40)}" role="img" aria-label="price against ${esc(c.xName)}">
       |${yAxis(ty, y, c.yUnit)}
       |<line class="axis" x1="$L" x2="${num(L + PW)}" y1="${num(T + PH)}" y2="${num(T + PH)}"/>
       |$xLabels<text x="${num(L + PW)}" y="${num(T + PH + 34)}" text-anchor="end">${esc(c.xName)}, ${esc(c.xUnit)}</text>
       |<g class="cloud">$dots</g>
       |<path d="$curve" fill="none" style="stroke:var(--ink)" stroke-width="2" stroke-linejoin="round"/>$end
       |<line class="cross" style="display:none"/><g class="dots"></g>
       |</svg>
       |<script type="application/json">${json(data)}</script>
       |</div>
       |<details><summary>Show the curve as a table</summary><div class="scroll"><table><thead><tr><th>${esc(c.xName)}, ${esc(c.xUnit)}</th><th>price, ${esc(c.yUnit)}</th></tr></thead><tbody>$rows</tbody></table></div></details>""".stripMargin

  // JSON safe to put inside a <script> tag
  private def json(v: ujson.Value): String = v.render().replace("</", "<\\/")
