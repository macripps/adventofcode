package aoc

import com.sun.net.httpserver.{HttpExchange, HttpServer}

import java.io.{BufferedReader, BufferedWriter, ByteArrayOutputStream, InputStreamReader, OutputStreamWriter}
import java.util.zip.{GZIPInputStream, GZIPOutputStream}
import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.{CountDownLatch, Executors}
import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters._

/**
 * Records snapshots of a grid as a solution runs, for the browser viewer in
 * src/main/resources/aoc/viz/index.html.
 *
 * Solutions call `viz.grid(...)` as often as they like (every step of a search
 * is fine). Frames are sampled by call count, not by time, so they are evenly
 * spaced through the work however fast it runs:
 *
 *  - with `every = N`, every Nth call is kept;
 *  - with `every = 0` (the default), every call is kept until a section holds
 *    `budget` frames; then every other stored frame is merged away and every
 *    second call is kept from then on, and so on. A short run is recorded step
 *    by step, and a long one becomes an even fast-forward of at most about
 *    `budget` frames.
 *
 * Each frame stores just the cells that changed since the previous one, with a
 * full keyframe every [[Viz.KeyframeEvery]] frames so the viewer can seek.
 *
 * `viz.metric(name, value)` records numbers to chart beside the grid (or on
 * their own). Those aren't sampled: every call is kept, merged into min/max
 * buckets once a series is long. They're written after the frames, one
 * `{"metrics": ...}` line per section.
 * Frames are served live at http://localhost:<port> and written to
 * `viz/<year>-day<day>.jsonl.gz` in the workspace at the end of the run, which can
 * be replayed with `bazel run //src/main/scala/aoc:viz -- <file>`.
 */
sealed trait Viz {
  /**
   * Offers the current state of a grid. `highlight` cells are drawn on top (the
   * head of a search, say). The grid is only read when a frame is kept, so
   * it's fine to pass the array you are mutating.
   */
  def grid(cells: Array[Array[Char]], label: String = "", highlight: Iterable[(Int, Int)] = Nil): Unit

  /** Same as [[grid]], for a grid held as lines of text. */
  def lines(rows: collection.Seq[String], label: String = "", highlight: Iterable[(Int, Int)] = Nil): Unit =
    grid(rows.map(_.toCharArray).toArray, label, highlight)

  /**
   * Offers the current state of some sparse points: a `Set[Point]` whose bounds
   * grow, say. Each layer gets its own colour and a line in the legend; later
   * layers are drawn over earlier ones. Within a part the view only grows, to
   * cover everything it has seen, and very large spreads are binned so the
   * picture stays under [[Viz.MaxCells]] cells. Sampled like [[grid]] frames,
   * and the points are only read when a frame is kept.
   *
   * {{{
   * viz.layers(Seq("rock" -> rocks, "sand" -> sand), highlight = Seq(falling))
   * }}}
   */
  def layers[T](layers: Seq[(String, Iterable[T])], label: String = "", highlight: Iterable[T] = Nil)(implicit xy: Viz.XY[T]): Unit

  /** Same as [[layers]], with a single layer. */
  final def points[T](pts: Iterable[T], label: String = "", highlight: Iterable[T] = Nil)(implicit xy: Viz.XY[T]): Unit =
    layers(Seq("points" -> pts), label, highlight)

  /**
   * Describes a graph to draw for this part: its nodes and edges, and optional
   * labels shown beside node names (a flow rate, say). Call it once per part
   * (again to replace the graph); then each [[nodes]] call is a frame. Nodes
   * named only in `edges` are added. The viewer lays it out: in layers when
   * `directed`, else with a force layout.
   */
  def graph(nodes: Iterable[String], edges: Iterable[(String, String)], directed: Boolean = false, labels: collection.Map[String, String] = Map.empty): Unit

  /**
   * Offers the state of the graph's nodes: each node's state ("visited",
   * "open", "current"...), coloured per state with a legend, and a `path` drawn
   * along the edges between its nodes in order. Nodes not mentioned have no
   * state; names the graph doesn't have are ignored. Sampled like [[grid]]
   * frames, and only read when a frame is kept. Does nothing before [[graph]].
   */
  def nodes(states: collection.Map[String, String], label: String = "", path: Seq[String] = Nil): Unit

  /**
   * Offers named counts, drawn as bars (on a log scale when they span orders of
   * magnitude), such as lanternfish by timer or polymer pairs. `highlight` names
   * are drawn in the highlight colour. At most [[Viz.BarsShown]] bars are kept.
   */
  def bars(values: Seq[(String, Double)], label: String = "", highlight: Iterable[String] = Nil): Unit

  /**
   * Offers a circular list for puzzles such as crab cups or marble games, listed
   * from the current item, which is drawn at the top. Only the first
   * [[Viz.RingShown]] items are read, so a lazy view over a huge ring is fine; give
   * `total` to say how big it really is. `highlight` holds indices into `items`.
   */
  def ring[T](items: Iterable[T], label: String = "", highlight: Iterable[Int] = Nil, total: Int = -1): Unit

  /**
   * Offers named values, such as a machine's registers, drawn as a table; the
   * viewer marks values that changed since the frame before. `highlight` names
   * rows to draw in the highlight colour. Give `listing` (a program, one
   * instruction per line) and `at` (the line about to run) to show the code
   * beside it with the current line marked. `rows` is only read for frames
   * that are kept, so a call per instruction of a long-running machine is cheap.
   */
  def table(rows: => Seq[(String, Any)], label: String = "", highlight: Iterable[String] = Nil, listing: collection.Seq[String] = Nil, at: Int = -1): Unit

  /**
   * Offers rows of inclusive intervals on a shared number line, such as firewall
   * rules or seed ranges, one row per name. `domain` fixes the axis so it doesn't
   * jump between frames; without it the axis fits the frame. `highlight` names
   * rows to draw in the highlight colour. Only read for frames that are kept.
   */
  def ranges(rows: => Seq[(String, Iterable[(Long, Long)])], label: String = "", highlight: Iterable[String] = Nil, domain: Option[(Long, Long)] = None): Unit

  /**
   * Sets the fixed picture behind this section's [[shapes]], such as a puzzle's
   * polygon or sensors: sent once, not with every frame.
   */
  def backdrop(shapes: Seq[Viz.Shape]): Unit

  /**
   * Offers geometry in real coordinates (y down), for puzzles too big to draw as
   * a grid, drawn over the section's [[backdrop]]. Each shape's layer picks its
   * colour; `highlight` names layers to draw in the highlight colour. Only read
   * for frames that are kept.
   */
  def shapes(shapes: => Seq[Viz.Shape], label: String = "", highlight: Iterable[String] = Nil): Unit

  /**
   * A named side panel, drawn beside the main picture: `viz.panel("registers").table(...)`.
   * Calls on a panel replace what it shows but don't make frames; the next frame
   * kept on the main picture (or by [[tick]]) carries every panel's latest state,
   * read only then. Panels take bars, rings, tables, ranges, shapes (with their
   * own backdrop) and small grids, sent whole; points, layers and graphs only go
   * on the main picture. Panels are cleared at each [[section]].
   */
  def panel(name: String): Viz

  /**
   * Points the viewer's camera at a box for the frames offered from now on:
   * (x0, y0) to (x1, y1) inclusive, in grid cells, or in puzzle coordinates for
   * [[points]] and [[layers]]. Between neighbouring frames the viewer flies from
   * one focus to the next; give `cut` when the picture itself changes (a new
   * level, say) to jump there instead. The viewer follows the focus until the
   * user zooms or pans (f or a double-click goes back to following), and
   * "Zoom to focus" in its footer (or z) switches between the focus and the
   * whole picture. Grids and points only; cleared by [[unfocus]] and at each
   * [[section]].
   */
  def focus(x0: Long, y0: Long, x1: Long, y1: Long, cut: Boolean = false): Unit

  /** Drops the [[focus]], so the viewer shows the whole picture again. */
  def unfocus(): Unit

  /** Offers a frame with no main picture, for runs that only draw [[panel]]s. */
  def tick(label: String = ""): Unit

  /**
   * Bookmarks this moment: records the latest state offered as a frame named
   * `name`, whatever sampling would have done. The viewer lists the bookmarks
   * and jumps between them. Thinning keeps bookmarked frames, unless they are
   * more than a quarter of the part's frames. Does nothing before the first
   * frame of a part.
   */
  def mark(name: String): Unit

  /**
   * Records a number to chart over time: queue size, best so far, cells left.
   * Unlike frames, every call is kept; a long series is merged into buckets
   * (keeping each bucket's min, max and last value) so it stays under
   * [[Viz.MetricPoints]] points. The viewer draws one chart per name, with a
   * cursor at the frame on screen.
   */
  final def metric(name: String, value: Double): Unit = recordMetric(name, value)

  /** Same as [[metric]], for counts. */
  final def metric(name: String, value: Long): Unit = recordMetric(name, value.toDouble)

  /** Same as [[metric]], for counts (without this, an Int could be either of the above). */
  final def metric(name: String, value: Int): Unit = recordMetric(name, value.toDouble)

  // The one to implement: overriding `metric` itself would make Int calls ambiguous on the subclass.
  protected def recordMetric(name: String, value: Double): Unit

  /** Starts a new section (each part is one): the next frame is a keyframe carrying this title. */
  def section(title: String): Unit

  /** Records the latest state offered, even if sampling would have skipped it. */
  def flush(): Unit
}

object Viz {
  val KeyframeEvery = 50

  /** The most points kept per metric series. */
  val MetricPoints = 1024

  /** The most cells a `points` picture is drawn with; bigger spreads are binned. */
  val MaxCells: Int = 1 << 20

  /** Most bars a [[Viz.bars]] frame keeps. */
  val BarsShown: Int = 400

  /** Most items of a [[Viz.ring]] that are drawn, counting from the current one. */
  val RingShown: Int = 120

  /** Most intervals of one [[Viz.ranges]] row that are kept. */
  val RangesShown: Int = 2000

  /** Geometry for [[Viz.shapes]] and [[Viz.backdrop]], in puzzle coordinates. */
  sealed trait Shape { def layer: String }
  object Shape {
    final case class Poly(points: Seq[(Double, Double)], layer: String = "", closed: Boolean = true) extends Shape
    final case class Rect(x0: Double, y0: Double, x1: Double, y1: Double, layer: String = "") extends Shape
    /** Everything within Manhattan distance `r` of the centre. */
    final case class Diamond(cx: Double, cy: Double, r: Double, layer: String = "") extends Shape
    final case class Line(x0: Double, y0: Double, x1: Double, y1: Double, layer: String = "") extends Shape
    final case class Dot(x: Double, y: Double, layer: String = "") extends Shape
  }

  /** Shapes as JSON: `{"layers": [names], "items": [[kind, layer, numbers...], ...]}`. */
  private def shapesJson(sb: java.lang.StringBuilder, shapes: Seq[Shape]): Unit = {
    val layers = mutable.LinkedHashMap[String, Int]()
    shapes.foreach(s => layers.getOrElseUpdate(s.layer, layers.size))
    sb.append("{\"layers\":[")
    layers.keys.zipWithIndex.foreach { case (n, i) => if (i > 0) sb.append(','); str(sb, n) }
    sb.append("],\"items\":[")
    def nums(xs: Double*): Unit = xs.foreach { x => sb.append(','); num(sb, x) }
    shapes.zipWithIndex.foreach { case (s, i) =>
      if (i > 0) sb.append(',')
      val l = layers(s.layer)
      s match {
        case Shape.Poly(pts, _, closed) =>
          sb.append("[\"p\",").append(l).append(',').append(if (closed) 1 else 0)
          pts.foreach { case (x, y) => nums(x, y) }
        case Shape.Rect(x0, y0, x1, y1, _) => sb.append("[\"r\",").append(l); nums(x0, y0, x1, y1)
        case Shape.Diamond(cx, cy, r, _) => sb.append("[\"d\",").append(l); nums(cx, cy, r)
        case Shape.Line(x0, y0, x1, y1, _) => sb.append("[\"l\",").append(l); nums(x0, y0, x1, y1)
        case Shape.Dot(x, y, _) => sb.append("[\"o\",").append(l); nums(x, y)
      }
      sb.append(']')
    }
    sb.append("]}")
  }

  /** How to read coordinates from a point type, so `points` takes `Point`, `LongPoint` and tuples alike. */
  trait XY[T] {
    def x(t: T): Long
    def y(t: T): Long
  }

  object XY {
    implicit val point: XY[Point] = new XY[Point] { def x(p: Point): Long = p.x; def y(p: Point): Long = p.y }
    implicit val longPoint: XY[LongPoint] = new XY[LongPoint] { def x(p: LongPoint): Long = p.x; def y(p: LongPoint): Long = p.y }
    implicit val intPair: XY[(Int, Int)] = new XY[(Int, Int)] { def x(p: (Int, Int)): Long = p._1; def y(p: (Int, Int)): Long = p._2 }
    implicit val longPair: XY[(Long, Long)] = new XY[(Long, Long)] { def x(p: (Long, Long)): Long = p._1; def y(p: (Long, Long)): Long = p._2 }
  }

  /** Layer i of a `points` picture is drawn as this character plus i, well away from anything a grid uses; ' ' is empty. */
  private[aoc] val LayerBase = 0x100

  /**
   * What a section's `points` pictures have covered so far. The bounds and the
   * scale only grow, so the picture doesn't jump about. When points land outside,
   * the bounds grow by half their size again in that direction: a change of
   * shape forces a keyframe, so growing a cell at a time (a rising tower) would
   * make every frame a keyframe. Layers are numbered in the order their names
   * first appear.
   */
  private[aoc] final class PointsView {
    var minX: Long = Long.MaxValue
    var minY: Long = Long.MaxValue
    var maxX: Long = Long.MinValue
    var maxY: Long = Long.MinValue
    var scale = 1L
    val layerNames: ArrayBuffer[String] = ArrayBuffer()

    def isEmpty: Boolean = minX > maxX

    /** Grows the bounds, with headroom, to include the box from (x0, y0) to (x1, y1). */
    def cover(x0: Long, y0: Long, x1: Long, y1: Long): Unit =
      if (isEmpty) { minX = x0; minY = y0; maxX = x1; maxY = y1 }
      else {
        val growX = math.max(4L, (maxX - minX + 1) / 2)
        val growY = math.max(4L, (maxY - minY + 1) / 2)
        if (x0 < minX) minX = x0 - growX
        if (x1 > maxX) maxX = x1 + growX
        if (y0 < minY) minY = y0 - growY
        if (y1 > maxY) maxY = y1 + growY
      }

    /** The keyframe fields that say how to read the cells: layer names, origin and scale. */
    def meta: String = {
      val sb = new java.lang.StringBuilder("\"pts\":{\"layers\":[")
      layerNames.zipWithIndex.foreach { case (n, i) => if (i > 0) sb.append(','); str(sb, n) }
      sb.append("],\"o\":[").append(if (isEmpty) 0 else minX).append(',').append(if (isEmpty) 0 else minY)
        .append("],\"s\":").append(scale).append('}').toString
    }
  }

  /**
   * Draws points into cells covering `view` (grown to include them first), one
   * character per layer, plus the cells holding `highlight` as x, y pairs.
   */
  private[aoc] def rasterise[T](layers: Seq[(String, Iterable[T])], highlight: Iterable[T], view: PointsView)(implicit xy: XY[T]): (Array[Array[Char]], Array[Int]) = {
    var x0, y0 = Long.MaxValue
    var x1, y1 = Long.MinValue
    def include(p: T): Unit = {
      val x = xy.x(p)
      val y = xy.y(p)
      if (x < x0) x0 = x
      if (x > x1) x1 = x
      if (y < y0) y0 = y
      if (y > y1) y1 = y
    }
    layers.foreach { case (name, pts) =>
      if (!view.layerNames.contains(name)) view.layerNames += name
      pts.foreach(include)
    }
    highlight.foreach(include)
    if (x0 <= x1) view.cover(x0, y0, x1, y1)
    if (view.isEmpty) (Array(Array(' ')), Array.empty[Int])
    else {
      val w = view.maxX - view.minX + 1
      val h = view.maxY - view.minY + 1
      def cols = (w + view.scale - 1) / view.scale
      def rows = (h + view.scale - 1) / view.scale
      while (cols * rows > MaxCells) view.scale *= 2
      val cells = Array.fill(rows.toInt)(Array.fill(cols.toInt)(' '))
      layers.foreach { case (name, pts) =>
        val ch = (LayerBase + view.layerNames.indexOf(name)).toChar
        pts.foreach { p =>
          cells(((xy.y(p) - view.minY) / view.scale).toInt)(((xy.x(p) - view.minX) / view.scale).toInt) = ch
        }
      }
      val hl = highlight.iterator.map(p => (((xy.x(p) - view.minX) / view.scale).toInt, ((xy.y(p) - view.minY) / view.scale).toInt))
        .distinct.flatMap { case (x, y) => Iterator(x, y) }.toArray
      (cells, hl)
    }
  }

  // ---- payloads for pictures that aren't cells, as JSON objects keyed by kind ----

  private def marks[A](names: Iterator[A], marked: A => Boolean, sb: java.lang.StringBuilder): Unit = {
    var first = true
    names.zipWithIndex.foreach { case (n, i) => if (marked(n)) { if (!first) sb.append(','); first = false; sb.append(i) } }
  }

  private def barsJson(values: Seq[(String, Double)], highlight: Iterable[String]): String = {
    val marked = highlight.toSet
    val shown = values.take(BarsShown)
    val sb = new java.lang.StringBuilder(shown.length * 16 + 64).append("{\"bars\":{\"names\":[")
    shown.iterator.zipWithIndex.foreach { case ((n, _), i) => if (i > 0) sb.append(','); str(sb, n) }
    sb.append("],\"values\":[")
    shown.iterator.zipWithIndex.foreach { case ((_, v), i) => if (i > 0) sb.append(','); num(sb, v) }
    sb.append("],\"hl\":[")
    marks(shown.iterator.map(_._1), marked, sb)
    sb.append("],\"total\":").append(values.size).append("}}").toString
  }

  private def ringJson[T](items: Iterable[T], highlight: Iterable[Int], total: Int): String = {
    // A view that loops round the circle would repeat itself past `total`.
    val shown = items.iterator.take(if (total >= 0) math.min(RingShown, total) else RingShown).map(_.toString).toVector
    val sb = new java.lang.StringBuilder(shown.length * 8 + 64).append("{\"ring\":{\"items\":[")
    shown.iterator.zipWithIndex.foreach { case (n, i) => if (i > 0) sb.append(','); str(sb, n) }
    sb.append("],\"hl\":[")
    var first = true
    highlight.iterator.filter(i => i >= 0 && i < shown.length).foreach { i => if (!first) sb.append(','); first = false; sb.append(i) }
    sb.append("],\"total\":").append(if (total >= 0) total else shown.length).append("}}").toString
  }

  private def tableJson(rows: Seq[(String, Any)], highlight: Iterable[String], listing: collection.Seq[String], at: Int): String = {
    val marked = highlight.toSet
    val sb = new java.lang.StringBuilder(rows.length * 16 + listing.length * 16 + 64).append("{\"table\":{\"keys\":[")
    rows.iterator.zipWithIndex.foreach { case ((k, _), i) => if (i > 0) sb.append(','); str(sb, k) }
    sb.append("],\"values\":[")
    rows.iterator.zipWithIndex.foreach { case ((_, v), i) => if (i > 0) sb.append(','); str(sb, String.valueOf(v)) }
    sb.append("],\"hl\":[")
    marks(rows.iterator.map(_._1), marked, sb)
    sb.append(']')
    if (listing.nonEmpty) {
      sb.append(",\"listing\":[")
      listing.iterator.zipWithIndex.foreach { case (l, i) => if (i > 0) sb.append(','); str(sb, l) }
      sb.append("],\"at\":").append(at)
    }
    sb.append("}}").toString
  }

  private def rangesJson(rows: Seq[(String, Iterable[(Long, Long)])], highlight: Iterable[String], domain: Option[(Long, Long)]): String = {
    val marked = highlight.toSet
    val sb = new java.lang.StringBuilder(256).append("{\"ranges\":{\"names\":[")
    rows.iterator.zipWithIndex.foreach { case ((n, _), i) => if (i > 0) sb.append(','); str(sb, n) }
    sb.append("],\"rows\":[")
    val totals = rows.iterator.zipWithIndex.map { case ((_, rs), i) =>
      if (i > 0) sb.append(',')
      sb.append('[')
      var n = 0
      rs.foreach { case (a, b) =>
        if (n < RangesShown) { if (n > 0) sb.append(','); sb.append(a).append(',').append(b) }
        n += 1
      }
      sb.append(']')
      n
    }.toVector
    sb.append("],\"totals\":[").append(totals.mkString(",")).append("],\"hl\":[")
    marks(rows.iterator.map(_._1), marked, sb)
    sb.append(']')
    domain.foreach { case (lo, hi) => sb.append(",\"domain\":[").append(lo).append(',').append(hi).append(']') }
    sb.append("}}").toString
  }

  private def shapeFrameJson(shapes: Seq[Shape], highlight: Iterable[String]): String = {
    val sb = new java.lang.StringBuilder(256).append("{\"shapes\":")
    shapesJson(sb, shapes)
    sb.setLength(sb.length - 1) // reopen the shapes object to add the highlight
    sb.append(",\"hl\":[")
    highlight.iterator.zipWithIndex.foreach { case (n, i) => if (i > 0) sb.append(','); str(sb, n) }
    sb.append("]}}").toString
  }

  /** A small grid for a side panel, sent whole: rows as strings, highlight as (x, y) pairs. */
  private def gridJson(cells: Array[Array[Char]], highlight: Iterable[(Int, Int)]): String = {
    val sb = new java.lang.StringBuilder(cells.length * (cells.headOption.fold(0)(_.length) + 3) + 64).append("{\"grid\":{\"rows\":[")
    cells.iterator.zipWithIndex.foreach { case (r, i) => if (i > 0) sb.append(','); str(sb, new String(r)) }
    sb.append("],\"hl\":[")
    highlight.iterator.zipWithIndex.foreach { case ((x, y), i) => if (i > 0) sb.append(','); sb.append('[').append(x).append(',').append(y).append(']') }
    sb.append("]}}").toString
  }

  /**
   * A named side panel of a [[Recorder]]: its calls replace what the panel
   * shows, and the next frame kept on the main picture carries it. Points,
   * layers and graphs only go on the main picture.
   */
  private final class PanelView(r: Recorder, name: String) extends Viz {
    private[this] def set(x: => String): Unit = r.setPanel(name, () => x)
    override def grid(cells: Array[Array[Char]], label: String, highlight: Iterable[(Int, Int)]): Unit = set(gridJson(cells, highlight))
    override def layers[T](layers: Seq[(String, Iterable[T])], label: String, highlight: Iterable[T])(implicit xy: XY[T]): Unit =
      throw new UnsupportedOperationException(s"panel $name: points and layers only go on the main picture")
    override def graph(nodes: Iterable[String], edges: Iterable[(String, String)], directed: Boolean, labels: collection.Map[String, String]): Unit =
      throw new UnsupportedOperationException(s"panel $name: graphs only go on the main picture")
    override def nodes(states: collection.Map[String, String], label: String, path: Seq[String]): Unit =
      throw new UnsupportedOperationException(s"panel $name: graphs only go on the main picture")
    override def bars(values: Seq[(String, Double)], label: String, highlight: Iterable[String]): Unit = set(barsJson(values, highlight))
    override def ring[T](items: Iterable[T], label: String, highlight: Iterable[Int], total: Int): Unit = set(ringJson(items, highlight, total))
    override def table(rows: => Seq[(String, Any)], label: String, highlight: Iterable[String], listing: collection.Seq[String], at: Int): Unit =
      set(tableJson(rows, highlight, listing, at))
    override def ranges(rows: => Seq[(String, Iterable[(Long, Long)])], label: String, highlight: Iterable[String], domain: Option[(Long, Long)]): Unit =
      set(rangesJson(rows, highlight, domain))
    override def backdrop(shapes: Seq[Shape]): Unit = r.setBackdrop(Some(name), shapes)
    override def shapes(shapes: => Seq[Shape], label: String, highlight: Iterable[String]): Unit = set(shapeFrameJson(shapes, highlight))
    override def focus(x0: Long, y0: Long, x1: Long, y1: Long, cut: Boolean): Unit =
      throw new UnsupportedOperationException(s"panel $name: focus only moves the main picture's camera")
    override def unfocus(): Unit = ()
    override def panel(name: String): Viz = r.panel(name)
    override def tick(label: String): Unit = r.tick(label)
    override def mark(name: String): Unit = r.mark(name)
    override protected def recordMetric(name: String, value: Double): Unit = r.metric(name, value)
    override def section(title: String): Unit = r.section(title)
    override def flush(): Unit = r.flush()
  }

  /** Recording off: every call is a no-op. */
  object Off extends Viz {
    override def grid(cells: Array[Array[Char]], label: String, highlight: Iterable[(Int, Int)]): Unit = ()
    override def layers[T](layers: Seq[(String, Iterable[T])], label: String, highlight: Iterable[T])(implicit xy: XY[T]): Unit = ()
    override def graph(nodes: Iterable[String], edges: Iterable[(String, String)], directed: Boolean, labels: collection.Map[String, String]): Unit = ()
    override def nodes(states: collection.Map[String, String], label: String, path: Seq[String]): Unit = ()
    override def bars(values: Seq[(String, Double)], label: String, highlight: Iterable[String]): Unit = ()
    override def ring[T](items: Iterable[T], label: String, highlight: Iterable[Int], total: Int): Unit = ()
    override def table(rows: => Seq[(String, Any)], label: String, highlight: Iterable[String], listing: collection.Seq[String], at: Int): Unit = ()
    override def ranges(rows: => Seq[(String, Iterable[(Long, Long)])], label: String, highlight: Iterable[String], domain: Option[(Long, Long)]): Unit = ()
    override def backdrop(shapes: Seq[Viz.Shape]): Unit = ()
    override def shapes(shapes: => Seq[Viz.Shape], label: String, highlight: Iterable[String]): Unit = ()
    override def focus(x0: Long, y0: Long, x1: Long, y1: Long, cut: Boolean): Unit = ()
    override def unfocus(): Unit = ()
    override def panel(name: String): Viz = this
    override def tick(label: String): Unit = ()
    override def mark(name: String): Unit = ()
    override protected def recordMetric(name: String, value: Double): Unit = ()
    override def section(title: String): Unit = ()
    override def flush(): Unit = ()
  }

  /**
   * One recorded frame: a keyframe (`rows` set) or the cells that changed
   * (`delta`, as x, y, char triples). `step` is the number of the grid call it
   * came from; `clock` counts every call in the section (grid and metric), so
   * frames line up with metric points.
   */
  private final class Frame(
    val step: Long,
    val clock: Long,
    val millis: Long,
    val section: String,
    val rows: Array[Array[Char]],
    val delta: Array[Int],
    val label: String,
    val highlight: Array[Int],
    val meta: String, // keyframes only: extra JSON fields saying how to read the cells ("" for a plain grid)
    val extra: String, // every frame: full state that isn't cells, such as bars or a ring, as a JSON object ("" for none)
    val panels: String, // every frame: side panels' states, as a JSON object keyed by panel name ("" for none)
    val mark: String = "", // a bookmark's name ("" for none)
    val focus: String = "", // the camera box from viz.focus, as a JSON array ("" for none)
  ) {
    def isKey: Boolean = rows != null

    lazy val json: String = {
      val sb = new java.lang.StringBuilder(if (isKey) rows.length * (rows.headOption.map(_.length).getOrElse(0) + 3) + 64 else delta.length * 6 + 64)
      sb.append("{\"n\":").append(step).append(",\"c\":").append(clock).append(",\"t\":").append(millis)
      if (isKey) {
        sb.append(",\"k\":1,\"section\":")
        str(sb, section)
        sb.append(",\"rows\":[")
        var y = 0
        while (y < rows.length) {
          if (y > 0) sb.append(',')
          str(sb, new String(rows(y)))
          y += 1
        }
        sb.append(']')
        if (meta.nonEmpty) sb.append(',').append(meta)
      } else {
        sb.append(",\"d\":[")
        var i = 0
        while (i < delta.length) {
          if (i > 0) sb.append(',')
          sb.append('[').append(delta(i)).append(',').append(delta(i + 1)).append(',')
          str(sb, delta(i + 2).toChar.toString)
          sb.append(']')
          i += 3
        }
        sb.append(']')
      }
      if (extra.nonEmpty) sb.append(",\"x\":").append(extra)
      if (panels.nonEmpty) sb.append(",\"p\":").append(panels)
      if (mark.nonEmpty) { sb.append(",\"mk\":"); str(sb, mark) }
      if (focus.nonEmpty) sb.append(",\"fc\":").append(focus)
      if (label.nonEmpty) {
        sb.append(",\"label\":")
        str(sb, label)
      }
      if (highlight.nonEmpty) {
        sb.append(",\"hl\":[")
        var i = 0
        while (i < highlight.length) {
          if (i > 0) sb.append(',')
          sb.append('[').append(highlight(i)).append(',').append(highlight(i + 1)).append(']')
          i += 2
        }
        sb.append(']')
      }
      sb.append('}').toString
    }
  }

  /**
   * A metric's values against the clock, in at most `cap` points. Values are
   * gathered into buckets of `stride` calls; each point is a bucket's last x,
   * last value, min and max. When the points run out, neighbouring pairs are
   * merged and the stride doubles, so a spike is never lost, only narrowed.
   */
  private[aoc] final class Series(cap: Int) {
    require(cap >= 2 && cap % 2 == 0, "cap must be even")
    private[this] val xs = new Array[Long](cap)
    private[this] val last = new Array[Double](cap)
    private[this] val lo = new Array[Double](cap)
    private[this] val hi = new Array[Double](cap)
    private[this] var n = 0
    private[this] var stride = 1
    // The bucket being filled.
    private[this] var inBucket = 0
    private[this] var bx = 0L
    private[this] var blast, blo, bhi = 0.0

    def add(x: Long, v: Double): Unit = {
      if (inBucket == 0) { blo = v; bhi = v }
      else { if (v < blo) blo = v; if (v > bhi) bhi = v }
      blast = v
      bx = x
      inBucket += 1
      if (inBucket == stride) {
        xs(n) = bx; last(n) = blast; lo(n) = blo; hi(n) = bhi
        n += 1
        inBucket = 0
        if (n == cap) halve() // leaves room for a part-filled bucket, so points never exceed cap
      }
    }

    private[this] def halve(): Unit = {
      var i = 0
      while (2 * i + 1 < n) {
        val a = 2 * i
        val b = a + 1
        xs(i) = xs(b); last(i) = last(b); lo(i) = math.min(lo(a), lo(b)); hi(i) = math.max(hi(a), hi(b))
        i += 1
      }
      n = i
      stride *= 2
    }

    /** (x, last, min, max) for every point, including a part-filled bucket. */
    def points: IndexedSeq[(Long, Double, Double, Double)] =
      (0 until n).map(i => (xs(i), last(i), lo(i), hi(i))) ++
        (if (inBucket > 0) Some((bx, blast, blo, bhi)) else None)

    /** As JSON: `[[x, last], ...]`, with `, min, max` added where they differ from last. */
    def json(sb: java.lang.StringBuilder): Unit = {
      sb.append('[')
      var first = true
      points.foreach { case (x, v, mn, mx) =>
        if (!first) sb.append(',')
        first = false
        sb.append('[').append(x).append(',')
        num(sb, v)
        // Double.compare, not !=, so a NaN bucket counts as flat.
        if (java.lang.Double.compare(mn, v) != 0 || java.lang.Double.compare(mx, v) != 0) {
          sb.append(','); num(sb, mn); sb.append(','); num(sb, mx)
        }
        sb.append(']')
      }
      sb.append(']')
    }
  }

  /** A number as JSON: whole numbers without ".0", and null for NaN and infinities (JSON has neither). */
  private def num(sb: java.lang.StringBuilder, v: Double): Unit =
    if (v.isNaN || v.isInfinite) sb.append("null")
    else if (v == math.rint(v) && math.abs(v) < 1e15) sb.append(v.toLong)
    else sb.append(v)

  /** What the server serves: frames by index, renumbered (a new `epoch`) when a recording is thinned out. */
  private[aoc] trait Source {
    /** (epoch, frames from `from` onwards as JSON, total frames, whether recording has finished) */
    def slice(from: Int, max: Int): (Int, Seq[String], Int, Boolean)

    /**
     * The metric series as a JSON array of `{"section", "series": {name: points}}`,
     * with a version number, or None if the version is still `since`.
     */
    def metrics(since: Long): Option[(Long, String)] = None

    /**
     * The graph structures as a JSON array of `{"section", "nodes", "labels",
     * "edges", "directed"}`, with a version number, or None if still `since`.
     */
    def graphs(since: Long): Option[(Long, String)] = None
  }

  /** Records frames, serves them on `port` and writes them to `file` when finished. */
  final class Recorder private[aoc] (file: Path, every: Int, budget: Int, port: Int) extends Viz with Source {
    private[this] val frames = ArrayBuffer[Frame]()
    private[this] var epoch = 0
    private[this] var finished = false
    private[this] val start = System.nanoTime()

    // The current section.
    private[this] var sectionTitle = ""
    private[this] var sectionStart = 0
    private[this] var stride = math.max(1, every)
    private[this] var calls = 0L
    private[this] var clock = 0L // every call in the section, grid or metric
    private[this] var sinceKey = 0
    private[this] var forceKey = true
    private[this] var prev: Array[Array[Char]] = Array.empty // the state the last frame left
    private[this] var prevLabel = ""
    private[this] var prevExtra = ""
    private[this] var prevPanels = ""
    private[this] var prevHighlight: Array[Int] = Array.empty
    private[this] var prevMeta = ""
    private[this] var prevFocus = ""
    private[this] var focusNow = "" // set by focus(); each offer takes a copy
    private[this] var pointsView = new PointsView

    // The latest call, kept so flush() can record it: a function giving the
    // cells, highlight (x, y pairs), keyframe meta and extra state, run only if a frame is kept.
    private[this] var pending: () => (Array[Array[Char]], Array[Int], String, String) = _
    private[this] var pendingLabel = ""
    private[this] var pendingStep = 0L
    private[this] var pendingClock = 0L
    private[this] var pendingRecorded = true
    private[this] var pendingMark = "" // set by mark(): the next frame recorded carries it, even if nothing changed
    private[this] var pendingFocus = ""

    // The graph of the current section: node numbers, and state names numbered as first seen.
    private[this] var nodeIndex: Map[String, Int] = Map.empty
    private[this] val nodeStates = ArrayBuffer[String]()
    // Graph structures by section, as JSON.
    private[this] val graphSections = mutable.LinkedHashMap[String, String]()
    // Shape backdrops by section, as JSON; sent alongside the graph structures.
    private[this] val backdropSections = mutable.LinkedHashMap[String, String]()
    private[this] var graphsVersion = 0L

    // Metric series by section, then by name, in the order first seen.
    private[this] val metricSections = mutable.LinkedHashMap[String, mutable.LinkedHashMap[String, Series]]()
    private[this] var metricsVersion = 0L

    private[this] val server = new Server(port, this)

    override def grid(cells: Array[Array[Char]], label: String, highlight: Iterable[(Int, Int)]): Unit =
      offer(label, () => (cells, highlight.iterator.flatMap { case (x, y) => Iterator(x, y) }.toArray, "", ""))

    override def layers[T](layers: Seq[(String, Iterable[T])], label: String, highlight: Iterable[T])(implicit xy: XY[T]): Unit =
      offer(label, () => {
        val (cells, hl) = rasterise(layers, highlight, pointsView)
        (cells, hl, pointsView.meta, "")
      })

    override def graph(nodes: Iterable[String], edges: Iterable[(String, String)], directed: Boolean, labels: collection.Map[String, String]): Unit = synchronized {
      val names = mutable.LinkedHashSet[String]()
      names ++= nodes
      edges.foreach { case (a, b) => names += a; names += b }
      val index = names.iterator.zipWithIndex.toMap
      val sb = new java.lang.StringBuilder("{\"section\":")
      str(sb, sectionTitle)
      sb.append(",\"nodes\":[")
      var first = true
      names.foreach { n => if (!first) sb.append(','); first = false; str(sb, n) }
      sb.append("],\"labels\":")
      if (labels.isEmpty) sb.append("null")
      else {
        sb.append('[')
        first = true
        names.foreach { n => if (!first) sb.append(','); first = false; labels.get(n).fold(sb.append("null"))(l => { str(sb, l); sb }) }
        sb.append(']')
      }
      sb.append(",\"edges\":[")
      first = true
      edges.foreach { case (a, b) => if (!first) sb.append(','); first = false; sb.append('[').append(index(a)).append(',').append(index(b)).append(']') }
      sb.append("],\"directed\":").append(directed).append('}')
      graphSections(sectionTitle) = sb.toString
      graphsVersion += 1
      nodeIndex = index
      nodeStates.clear()
      forceKey = true
    }

    override def nodes(states: collection.Map[String, String], label: String, path: Seq[String]): Unit =
      if (nodeIndex.nonEmpty) offer(label, () => {
        val row = Array.fill(nodeIndex.size)(' ')
        states.foreach { case (name, state) =>
          nodeIndex.get(name).foreach { i =>
            var s = nodeStates.indexOf(state)
            if (s < 0) { nodeStates += state; s = nodeStates.length - 1 }
            row(i) = (LayerBase + s).toChar
          }
        }
        val hl = path.iterator.flatMap(nodeIndex.get).flatMap(i => Iterator(i, 0)).toArray
        val meta = new java.lang.StringBuilder("\"graph\":{\"states\":[")
        nodeStates.zipWithIndex.foreach { case (n, i) => if (i > 0) meta.append(','); str(meta, n) }
        (Array(row), hl, meta.append("]}").toString, "")
      })

    // Frames whose picture isn't cells hold one blank cell.
    private[this] def blank = Array(Array(' '))
    private[this] def offerX(label: String, x: () => String): Unit = offer(label, () => (blank, Array.emptyIntArray, "", x()))

    override def bars(values: Seq[(String, Double)], label: String, highlight: Iterable[String]): Unit =
      offerX(label, () => barsJson(values, highlight))
    override def ring[T](items: Iterable[T], label: String, highlight: Iterable[Int], total: Int): Unit =
      offerX(label, () => ringJson(items, highlight, total))
    override def table(rows: => Seq[(String, Any)], label: String, highlight: Iterable[String], listing: collection.Seq[String], at: Int): Unit =
      offerX(label, () => tableJson(rows, highlight, listing, at))
    override def ranges(rows: => Seq[(String, Iterable[(Long, Long)])], label: String, highlight: Iterable[String], domain: Option[(Long, Long)]): Unit =
      offerX(label, () => rangesJson(rows, highlight, domain))
    override def backdrop(shapes: Seq[Viz.Shape]): Unit = setBackdrop(None, shapes)
    override def shapes(shapes: => Seq[Viz.Shape], label: String, highlight: Iterable[String]): Unit =
      offerX(label, () => shapeFrameJson(shapes, highlight))
    override def tick(label: String): Unit = offerX(label, () => "{}")

    override def focus(x0: Long, y0: Long, x1: Long, y1: Long, cut: Boolean): Unit = synchronized {
      focusNow = s"[${math.min(x0, x1)},${math.min(y0, y1)},${math.max(x0, x1)},${math.max(y0, y1)}${if (cut) ",1" else ""}]"
    }
    override def unfocus(): Unit = synchronized { focusNow = "" }

    // A frame of its own rather than a name added to the last one, which the
    // viewer may already have fetched.
    override def mark(name: String): Unit = synchronized {
      if (pending != null) {
        pendingMark = name
        record()
        pendingMark = ""
      }
    }

    // Side panels: each one's latest state, as a function giving its JSON, read
    // when a frame is kept. Calls on panels don't make frames of their own.
    private[this] val panels = mutable.LinkedHashMap[String, () => String]()
    override def panel(name: String): Viz = new PanelView(this, name)
    private[aoc] def setPanel(name: String, x: () => String): Unit = synchronized { panels(name) = x }

    private[aoc] def setBackdrop(panel: Option[String], shapes: Seq[Viz.Shape]): Unit = synchronized {
      val sb = new java.lang.StringBuilder("{\"section\":")
      str(sb, sectionTitle)
      panel.foreach { p => sb.append(",\"panel\":"); str(sb, p) }
      sb.append(",\"backdrop\":")
      shapesJson(sb, shapes)
      backdropSections(sectionTitle + panel.fold("")("\u0000" + _)) = sb.append('}').toString
      graphsVersion += 1
    }

    private[this] def offer(label: String, frame: () => (Array[Array[Char]], Array[Int], String, String)): Unit = {
      calls += 1
      clock += 1
      pending = frame
      pendingLabel = label
      pendingFocus = focusNow
      pendingStep = calls
      pendingClock = clock
      pendingRecorded = false
      if (calls % stride == 0) record()
    }

    override protected def recordMetric(name: String, value: Double): Unit = synchronized {
      clock += 1
      metricSections.getOrElseUpdate(sectionTitle, mutable.LinkedHashMap())
        .getOrElseUpdate(name, new Series(MetricPoints))
        .add(clock, value)
      metricsVersion += 1
    }

    override def section(title: String): Unit = synchronized {
      flush()
      sectionTitle = title
      sectionStart = frames.length
      stride = math.max(1, every)
      calls = 0
      clock = 0
      forceKey = true
      pending = null
      pendingRecorded = true
      pointsView = new PointsView
      nodeIndex = Map.empty
      nodeStates.clear()
      panels.clear()
      focusNow = ""
    }

    override def flush(): Unit = if (pending != null && !pendingRecorded) record()

    private[this] def record(): Unit = synchronized {
      recordLocked()
      pendingRecorded = true
      if (every <= 0 && frames.length - sectionStart > budget) thin()
    }

    // A plain method, so the early return below is a local one.
    private[this] def recordLocked(): Unit = {
      val (cells, highlight, meta, extra) = pending()
      val panelsNow = if (panels.isEmpty) "" else {
        val sb = new java.lang.StringBuilder("{")
        panels.zipWithIndex.foreach { case ((n, x), i) => if (i > 0) sb.append(','); str(sb, n); sb.append(':').append(x()) }
        sb.append('}').toString
      }
      val millis = (System.nanoTime() - start) / 1000000
      if (forceKey || !sameShape(prev, cells) || meta != prevMeta || sinceKey >= KeyframeEvery) {
        prev = cells.map(_.clone())
        frames += new Frame(pendingStep, pendingClock, millis, sectionTitle, prev.map(_.clone()), null, pendingLabel, highlight, meta, extra, panelsNow, pendingMark, pendingFocus)
        prevMeta = meta
        sinceKey = 0
        forceKey = false
      } else {
        val delta = mutable.ArrayBuilder.make[Int]
        var y = 0
        while (y < cells.length) {
          val row = cells(y)
          val prow = prev(y)
          var x = 0
          while (x < row.length) {
            if (row(x) != prow(x)) {
              delta += x += y += row(x).toInt
              prow(x) = row(x)
            }
            x += 1
          }
          y += 1
        }
        val d = delta.result()
        if (pendingMark.isEmpty && d.isEmpty && pendingLabel == prevLabel && extra == prevExtra && panelsNow == prevPanels && pendingFocus == prevFocus && java.util.Arrays.equals(highlight, prevHighlight)) return // nothing new
        frames += new Frame(pendingStep, pendingClock, millis, sectionTitle, null, d, pendingLabel, highlight, "", extra, panelsNow, pendingMark, pendingFocus)
        sinceKey += 1
      }
      prevLabel = pendingLabel
      prevExtra = extra
      prevPanels = panelsNow
      prevFocus = pendingFocus
      prevHighlight = highlight
    }

    /**
     * Halves the current section: keeps its first frame and every second frame
     * after it, folding the changes of each dropped frame into the next kept
     * one, and keeps every second call from now on. Keyframes are placed afresh.
     */
    private[this] def thin(): Unit = {
      val section = frames.slice(sectionStart, frames.length)
      var state: Array[Array[Char]] = null
      var meta = ""
      var needKey = false // the shape or meta changed since the last kept frame, so a delta can't express it
      val changed = mutable.LinkedHashSet[(Int, Int)]() // cells touched since the last kept frame
      val out = ArrayBuffer[Frame]()
      var outSinceKey = 0
      // Bookmarked frames are kept, unless there are so many that keeping them
      // would stop thinning from shrinking the section; then a dropped bookmark
      // moves to the next kept frame that has none.
      val keepMarks = section.count(_.mark.nonEmpty) <= section.length / 4
      var carried = ""
      section.zipWithIndex.foreach { case (f, i) =>
        if (f.isKey) {
          if (state == null || !sameShape(state, f.rows) || f.meta != meta) needKey = true
          else for (y <- f.rows.indices; x <- f.rows(y).indices if f.rows(y)(x) != state(y)(x)) changed += ((x, y))
          state = f.rows.map(_.clone())
          meta = f.meta
        } else {
          var j = 0
          while (j < f.delta.length) {
            state(f.delta(j + 1))(f.delta(j)) = f.delta(j + 2).toChar
            changed += ((f.delta(j), f.delta(j + 1)))
            j += 3
          }
        }
        if (f.mark.nonEmpty) carried = f.mark
        val keep = i == 0 || i % 2 == 0 || i == section.length - 1 || (keepMarks && f.mark.nonEmpty)
        if (keep) {
          val mark = if (f.mark.nonEmpty) f.mark else carried
          carried = ""
          if (out.isEmpty || needKey || outSinceKey >= KeyframeEvery) {
            out += new Frame(f.step, f.clock, f.millis, f.section, state.map(_.clone()), null, f.label, f.highlight, meta, f.extra, f.panels, mark, f.focus)
            outSinceKey = 0
            needKey = false
          } else {
            val d = new Array[Int](changed.size * 3)
            var j = 0
            changed.foreach { case (x, y) => d(j) = x; d(j + 1) = y; d(j + 2) = state(y)(x).toInt; j += 3 }
            out += new Frame(f.step, f.clock, f.millis, f.section, null, d, f.label, f.highlight, "", f.extra, f.panels, mark, f.focus)
            outSinceKey += 1
          }
          changed.clear()
        }
      }
      frames.remove(sectionStart, frames.length - sectionStart)
      frames ++= out
      sinceKey = outSinceKey
      if (state != null) { prev = state.map(_.clone()); prevMeta = meta } // what the kept frames now leave
      // Capped: bookmarks record whatever the stride, so it can be doubled many times.
      if (stride < (1 << 30)) stride *= 2
      epoch += 1
    }

    private[this] def sameShape(a: Array[Array[Char]], b: Array[Array[Char]]): Boolean =
      a.length == b.length && a.indices.forall(y => a(y).length == b(y).length)

    override def slice(from: Int, max: Int): (Int, Seq[String], Int, Boolean) = synchronized {
      val until = math.min(frames.length, from + max)
      (epoch, (from until until).map(frames(_).json), frames.length, finished)
    }

    override def metrics(since: Long): Option[(Long, String)] = synchronized {
      if (since == metricsVersion) None
      else {
        val sb = new java.lang.StringBuilder("[")
        var first = true
        metricSections.foreach { case (title, series) =>
          if (!first) sb.append(',')
          first = false
          metricSection(sb, title, series)
        }
        Some((metricsVersion, sb.append(']').toString))
      }
    }

    override def graphs(since: Long): Option[(Long, String)] = synchronized {
      if (since == graphsVersion) None
      else Some((graphsVersion, (graphSections.values ++ backdropSections.values).mkString("[", ",", "]")))
    }

    private[this] def metricSection(sb: java.lang.StringBuilder, title: String, series: mutable.LinkedHashMap[String, Series]): Unit = {
      sb.append("{\"section\":")
      str(sb, title)
      sb.append(",\"series\":{")
      var first = true
      series.foreach { case (name, s) =>
        if (!first) sb.append(',')
        first = false
        str(sb, name)
        sb.append(':')
        s.json(sb)
      }
      sb.append("}}")
    }

    /** Records the final state, writes the file and tells viewers no more frames are coming. */
    def finish(): Unit = synchronized {
      flush()
      Files.createDirectories(file.getParent)
      val out = new BufferedWriter(new OutputStreamWriter(new GZIPOutputStream(Files.newOutputStream(file), 1 << 16), StandardCharsets.UTF_8))
      try {
        frames.foreach { f => out.write(f.json); out.newLine() }
        // Graphs and metrics go last, one line per section, marked so readers can tell them from frames.
        (graphSections.values ++ backdropSections.values).foreach { g => out.write(GraphPrefix + g + "}"); out.newLine() }
        metricSections.foreach { case (title, series) =>
          val sb = new java.lang.StringBuilder(MetricsPrefix)
          metricSection(sb, title, series)
          out.write(sb.append('}').toString)
          out.newLine()
        }
      } finally out.close()
      // An uncompressed recording from before files were gzipped would otherwise sit
      // beside this one, out of date.
      if (file.getFileName.toString.endsWith(".gz")) Files.deleteIfExists(Viz.plain(file))
      finished = true
    }

    def url: String = server.url
    def frameCount: Int = synchronized(frames.length)
    def path: Path = file

    /** Keeps serving until the process is stopped. */
    def hold(): Unit = server.hold()

    /** Stops serving. Needed for the process to exit: the HTTP server's thread isn't a daemon. */
    def stop(): Unit = server.stop()
  }

  /** Starts recording a run of `year`/`day`. `every = 0` samples automatically within `budget` frames per section. */
  def record(year: Int, day: Int, port: Int, every: Int, budget: Int): Recorder = {
    val dir = sys.env.get("BUILD_WORKSPACE_DIRECTORY").map(Paths.get(_)).getOrElse(Paths.get("."))
    new Recorder(dir.resolve("viz").resolve(s"$year-day$day.jsonl.gz"), every, math.max(2, budget), port)
  }

  /** `x.jsonl` for `x.jsonl.gz`. */
  private[aoc] def plain(gz: Path): Path = gz.resolveSibling(gz.getFileName.toString.stripSuffix(".gz"))

  /** The lines of a recording, gzipped (`.gz`, or starting with gzip's magic bytes) or not. */
  private[aoc] def readLines(file: Path): Vector[String] = {
    val raw = new java.io.BufferedInputStream(Files.newInputStream(file))
    raw.mark(2)
    val gzipped = raw.read() == 0x1f && raw.read() == 0x8b
    raw.reset()
    val in = new BufferedReader(new InputStreamReader(if (gzipped) new GZIPInputStream(raw, 1 << 16) else raw, StandardCharsets.UTF_8))
    try Iterator.continually(in.readLine()).takeWhile(_ != null).filter(_.nonEmpty).toVector finally in.close()
  }

  /** Starts a line of a recording that holds one section's metrics rather than a frame. */
  private[aoc] val MetricsPrefix = "{\"metrics\":"

  /** Starts a line of a recording that holds one section's graph structure rather than a frame. */
  private[aoc] val GraphPrefix = "{\"graph\":"

  /** Serves the frames of a recorded run. */
  def replay(file: Path, port: Int): Server = {
    val all = readLines(file)
    def side(prefix: String) = {
      val ls = all.filter(_.startsWith(prefix))
      if (ls.isEmpty) None else Some((1L, ls.map(l => l.substring(prefix.length, l.length - 1)).mkString("[", ",", "]")))
    }
    val lines = all.filterNot(l => l.startsWith(MetricsPrefix) || l.startsWith(GraphPrefix))
    val metricsJson = side(MetricsPrefix)
    val graphsJson = side(GraphPrefix)
    new Server(port, new Source {
      override def slice(from: Int, max: Int) = (0, lines.slice(from, from + max), lines.length, true)
      override def metrics(since: Long) = if (since == 1L) None else metricsJson
      override def graphs(since: Long) = if (since == 1L) None else graphsJson
    })
  }

  /** Opens the viewer in the default browser, if there is one. */
  def open(url: String): Unit = {
    val os = sys.props.getOrElse("os.name", "").toLowerCase
    val cmd = if (os.contains("mac")) Some("open") else if (os.contains("linux")) Some("xdg-open") else None
    cmd.foreach { c =>
      try new ProcessBuilder(c, url).inheritIO().start()
      catch { case _: Exception => () }
    }
  }

  /**
   * Serves the viewer page and the frames: `/frames?from=N` returns frames N
   * onwards, the epoch (which changes when earlier frames were renumbered), and
   * whether recording has finished.
   */
  final class Server private[Viz] (port: Int, source: Source) {
    private[this] val stopped = new CountDownLatch(1)

    private[this] val http = HttpServer.create(new InetSocketAddress("127.0.0.1", port), 0)
    http.setExecutor(Executors.newCachedThreadPool(r => {
      val t = new Thread(r, "viz-http")
      t.setDaemon(true)
      t
    }))
    http.createContext("/", (ex: HttpExchange) => {
      val path = ex.getRequestURI.getPath
      if (path == "/" || path == "/index.html") page(ex)
      else if (path == "/frames") framesFrom(ex)
      else respond(ex, 404, "text/plain", "not found".getBytes(StandardCharsets.UTF_8))
    })
    http.start()

    val url: String = s"http://localhost:${http.getAddress.getPort}/"

    def hold(): Unit = stopped.await()
    def stop(): Unit = { http.stop(0); stopped.countDown() }

    // Under `bazel run`, read the page from the source tree on every request, so edits
    // to index.html show on reload without restarting; otherwise use the bundled copy.
    private[this] val sourcePage: Option[java.nio.file.Path] =
      sys.env.get("BUILD_WORKSPACE_DIRECTORY")
        .map(java.nio.file.Paths.get(_, "src/main/resources/aoc/viz/index.html"))
        .filter(java.nio.file.Files.isRegularFile(_))

    private[this] def page(ex: HttpExchange): Unit = {
      val in = sourcePage.map(java.nio.file.Files.newInputStream(_))
        .getOrElse(getClass.getResourceAsStream("/aoc/viz/index.html"))
      if (in == null) respond(ex, 500, "text/plain", "viewer page missing from the classpath".getBytes(StandardCharsets.UTF_8))
      else try respond(ex, 200, "text/html; charset=utf-8", in.readAllBytes()) finally in.close()
    }

    private[this] def framesFrom(ex: HttpExchange): Unit = {
      val from = Option(ex.getRequestURI.getQuery).toSeq.flatMap(_.split('&'))
        .collectFirst { case s"from=$n" => n.toIntOption.getOrElse(0) }.getOrElse(0)
      def param(name: String) = Option(ex.getRequestURI.getQuery).toSeq.flatMap(_.split('&'))
        .collectFirst { case s"$k=$v" if k == name => v.toLongOption.getOrElse(-1L) }.getOrElse(-1L)
      val since = param("m")
      val graphsSince = param("g")
      val (epoch, batch, total, finished) = source.slice(math.max(0, from), 2000)
      val body = new java.lang.StringBuilder(batch.map(_.length + 1).sum + 96)
      body.append("{\"epoch\":").append(epoch).append(",\"total\":").append(total)
        .append(",\"done\":").append(finished && from + batch.length >= total).append(",\"frames\":[")
      batch.zipWithIndex.foreach { case (f, i) => if (i > 0) body.append(','); body.append(f) }
      body.append(']')
      source.metrics(since).foreach { case (version, json) => body.append(",\"mv\":").append(version).append(",\"metrics\":").append(json) }
      source.graphs(graphsSince).foreach { case (version, json) => body.append(",\"gv\":").append(version).append(",\"graphs\":").append(json) }
      body.append('}')
      respond(ex, 200, "application/json", body.toString.getBytes(StandardCharsets.UTF_8))
    }

    private[this] def respond(ex: HttpExchange, status: Int, contentType: String, raw: Array[Byte]): Unit = {
      ex.getResponseHeaders.set("Content-Type", contentType)
      ex.getResponseHeaders.set("Cache-Control", "no-store")
      // Frames compress 5-12x; worth it even on localhost for big recordings.
      val gzip = raw.length > 1024 && Option(ex.getRequestHeaders.getFirst("Accept-Encoding")).exists(_.contains("gzip"))
      val body = if (!gzip) raw else {
        val bytes = new ByteArrayOutputStream(raw.length / 4)
        val z = new GZIPOutputStream(bytes)
        try z.write(raw) finally z.close()
        ex.getResponseHeaders.set("Content-Encoding", "gzip")
        bytes.toByteArray
      }
      ex.sendResponseHeaders(status, body.length.toLong)
      val os = ex.getResponseBody
      try os.write(body) finally os.close()
    }
  }

  private def str(sb: java.lang.StringBuilder, s: String): Unit = {
    sb.append('"')
    var i = 0
    while (i < s.length) {
      val c = s.charAt(i)
      c match {
        case '"' => sb.append("\\\"")
        case '\\' => sb.append("\\\\")
        case '\n' => sb.append("\\n")
        case '\r' => sb.append("\\r")
        case '\t' => sb.append("\\t")
        case _ if c < 0x20 => sb.append(f"\\u${c.toInt}%04x")
        case _ => sb.append(c)
      }
      i += 1
    }
    sb.append('"')
  }
}

/** Replays a recorded run: `bazel run //src/main/scala/aoc:viz -- viz/2026-day9.jsonl.gz`. */
object VizReplay {
  def main(args: Array[String]): Unit = {
    val dir = sys.env.get("BUILD_WORKING_DIRECTORY").map(Paths.get(_)).getOrElse(Paths.get("."))
    val named = dir.resolve(args.headOption.getOrElse(sys.error("usage: viz <file.jsonl.gz> [port]")))
    // Recordings are gzipped now; accept the old name too.
    val gz = named.resolveSibling(named.getFileName.toString + ".gz")
    val file = if (!Files.exists(named) && Files.exists(gz)) gz else named
    val port = args.lift(1).flatMap(_.toIntOption).getOrElse(8099)
    val server = Viz.replay(file, port)
    println(s"Replaying $file at ${server.url} (Ctrl-C to stop)")
    if (!sys.env.contains("VIZ_NO_OPEN")) Viz.open(server.url)
    server.hold()
  }
}
