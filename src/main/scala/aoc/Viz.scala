package aoc

import com.sun.net.httpserver.{HttpExchange, HttpServer}

import java.io.{BufferedWriter, FileWriter}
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
 * Frames are served live at http://localhost:<port> and written to
 * `viz/<year>-day<day>.jsonl` in the workspace at the end of the run, which can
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

  /** Starts a new section (each part is one): the next frame is a keyframe carrying this title. */
  def section(title: String): Unit

  /** Records the latest state offered, even if sampling would have skipped it. */
  def flush(): Unit
}

object Viz {
  val KeyframeEvery = 50

  /** Recording off: every call is a no-op. */
  object Off extends Viz {
    override def grid(cells: Array[Array[Char]], label: String, highlight: Iterable[(Int, Int)]): Unit = ()
    override def section(title: String): Unit = ()
    override def flush(): Unit = ()
  }

  /**
   * One recorded frame: a keyframe (`rows` set) or the cells that changed
   * (`delta`, as x, y, char triples). `step` is the number of the call it came from.
   */
  private final class Frame(
    val step: Long,
    val millis: Long,
    val section: String,
    val rows: Array[Array[Char]],
    val delta: Array[Int],
    val label: String,
    val highlight: Array[Int],
  ) {
    def isKey: Boolean = rows != null

    lazy val json: String = {
      val sb = new java.lang.StringBuilder(if (isKey) rows.length * (rows.headOption.map(_.length).getOrElse(0) + 3) + 64 else delta.length * 6 + 64)
      sb.append("{\"n\":").append(step).append(",\"t\":").append(millis)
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

  /** What the server serves: frames by index, renumbered (a new `epoch`) when a recording is thinned out. */
  private[aoc] trait Source {
    /** (epoch, frames from `from` onwards as JSON, total frames, whether recording has finished) */
    def slice(from: Int, max: Int): (Int, Seq[String], Int, Boolean)
  }

  /** Records frames, serves them on `port` and writes them to `file` when finished. */
  final class Recorder private[Viz] (file: Path, every: Int, budget: Int, port: Int) extends Viz with Source {
    private[this] val frames = ArrayBuffer[Frame]()
    private[this] var epoch = 0
    private[this] var finished = false
    private[this] val start = System.nanoTime()

    // The current section.
    private[this] var sectionTitle = ""
    private[this] var sectionStart = 0
    private[this] var stride = math.max(1, every)
    private[this] var calls = 0L
    private[this] var sinceKey = 0
    private[this] var forceKey = true
    private[this] var prev: Array[Array[Char]] = Array.empty // the state the last frame left
    private[this] var prevLabel = ""
    private[this] var prevHighlight: Array[Int] = Array.empty

    // The latest call, kept by reference so flush() can record it.
    private[this] var pending: Array[Array[Char]] = _
    private[this] var pendingLabel = ""
    private[this] var pendingHighlight: Iterable[(Int, Int)] = Nil
    private[this] var pendingStep = 0L
    private[this] var pendingRecorded = true

    private[this] val server = new Server(port, this)

    override def grid(cells: Array[Array[Char]], label: String, highlight: Iterable[(Int, Int)]): Unit = {
      calls += 1
      pending = cells
      pendingLabel = label
      pendingHighlight = highlight
      pendingStep = calls
      pendingRecorded = false
      if (calls % stride == 0) record()
    }

    override def section(title: String): Unit = synchronized {
      flush()
      sectionTitle = title
      sectionStart = frames.length
      stride = math.max(1, every)
      calls = 0
      forceKey = true
      pending = null
      pendingRecorded = true
    }

    override def flush(): Unit = if (pending != null && !pendingRecorded) record()

    private[this] def record(): Unit = synchronized {
      recordLocked()
      pendingRecorded = true
      if (every <= 0 && frames.length - sectionStart > budget) thin()
    }

    // A plain method, so the early return below is a local one.
    private[this] def recordLocked(): Unit = {
      val cells = pending
      val highlight = pendingHighlight.iterator.flatMap { case (x, y) => Iterator(x, y) }.toArray
      val millis = (System.nanoTime() - start) / 1000000
      val sameShape = prev.length == cells.length && prev.indices.forall(y => prev(y).length == cells(y).length)
      if (forceKey || !sameShape || sinceKey >= KeyframeEvery) {
        prev = cells.map(_.clone())
        frames += new Frame(pendingStep, millis, sectionTitle, prev.map(_.clone()), null, pendingLabel, highlight)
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
        if (d.isEmpty && pendingLabel == prevLabel && java.util.Arrays.equals(highlight, prevHighlight)) return // nothing new
        frames += new Frame(pendingStep, millis, sectionTitle, null, d, pendingLabel, highlight)
        sinceKey += 1
      }
      prevLabel = pendingLabel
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
      val changed = mutable.LinkedHashSet[(Int, Int)]() // cells touched since the last kept frame
      val out = ArrayBuffer[Frame]()
      var outSinceKey = 0
      section.zipWithIndex.foreach { case (f, i) =>
        if (f.isKey) {
          if (state != null) for (y <- f.rows.indices; x <- f.rows(y).indices if f.rows(y)(x) != state(y)(x)) changed += ((x, y))
          state = f.rows.map(_.clone())
        } else {
          var j = 0
          while (j < f.delta.length) {
            state(f.delta(j + 1))(f.delta(j)) = f.delta(j + 2).toChar
            changed += ((f.delta(j), f.delta(j + 1)))
            j += 3
          }
        }
        val keep = i == 0 || i % 2 == 0 || i == section.length - 1
        if (keep) {
          if (out.isEmpty || outSinceKey >= KeyframeEvery) {
            out += new Frame(f.step, f.millis, f.section, state.map(_.clone()), null, f.label, f.highlight)
            outSinceKey = 0
          } else {
            val d = new Array[Int](changed.size * 3)
            var j = 0
            changed.foreach { case (x, y) => d(j) = x; d(j + 1) = y; d(j + 2) = state(y)(x).toInt; j += 3 }
            out += new Frame(f.step, f.millis, f.section, null, d, f.label, f.highlight)
            outSinceKey += 1
          }
          changed.clear()
        }
      }
      frames.remove(sectionStart, frames.length - sectionStart)
      frames ++= out
      sinceKey = outSinceKey
      stride *= 2
      epoch += 1
    }

    override def slice(from: Int, max: Int): (Int, Seq[String], Int, Boolean) = synchronized {
      val until = math.min(frames.length, from + max)
      (epoch, (from until until).map(frames(_).json), frames.length, finished)
    }

    /** Records the final state, writes the file and tells viewers no more frames are coming. */
    def finish(): Unit = synchronized {
      flush()
      Files.createDirectories(file.getParent)
      val out = new BufferedWriter(new FileWriter(file.toFile, StandardCharsets.UTF_8))
      try frames.foreach { f => out.write(f.json); out.newLine() } finally out.close()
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
    new Recorder(dir.resolve("viz").resolve(s"$year-day$day.jsonl"), every, math.max(2, budget), port)
  }

  /** Serves the frames of a recorded run. */
  def replay(file: Path, port: Int): Server = {
    val lines = Files.readAllLines(file, StandardCharsets.UTF_8).asScala.filter(_.nonEmpty).toVector
    new Server(port, (from: Int, max: Int) => (0, lines.slice(from, from + max), lines.length, true))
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

    private[this] def page(ex: HttpExchange): Unit = {
      val in = getClass.getResourceAsStream("/aoc/viz/index.html")
      if (in == null) respond(ex, 500, "text/plain", "viewer page missing from the classpath".getBytes(StandardCharsets.UTF_8))
      else try respond(ex, 200, "text/html; charset=utf-8", in.readAllBytes()) finally in.close()
    }

    private[this] def framesFrom(ex: HttpExchange): Unit = {
      val from = Option(ex.getRequestURI.getQuery).toSeq.flatMap(_.split('&'))
        .collectFirst { case s"from=$n" => n.toIntOption.getOrElse(0) }.getOrElse(0)
      val (epoch, batch, total, finished) = source.slice(math.max(0, from), 2000)
      val body = new java.lang.StringBuilder(batch.map(_.length + 1).sum + 96)
      body.append("{\"epoch\":").append(epoch).append(",\"total\":").append(total)
        .append(",\"done\":").append(finished && from + batch.length >= total).append(",\"frames\":[")
      batch.zipWithIndex.foreach { case (f, i) => if (i > 0) body.append(','); body.append(f) }
      body.append("]}")
      respond(ex, 200, "application/json", body.toString.getBytes(StandardCharsets.UTF_8))
    }

    private[this] def respond(ex: HttpExchange, status: Int, contentType: String, body: Array[Byte]): Unit = {
      ex.getResponseHeaders.set("Content-Type", contentType)
      ex.getResponseHeaders.set("Cache-Control", "no-store")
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

/** Replays a recorded run: `bazel run //src/main/scala/aoc:viz -- viz/2026-day9.jsonl`. */
object VizReplay {
  def main(args: Array[String]): Unit = {
    val dir = sys.env.get("BUILD_WORKING_DIRECTORY").map(Paths.get(_)).getOrElse(Paths.get("."))
    val file = dir.resolve(args.headOption.getOrElse(sys.error("usage: viz <file.jsonl> [port]")))
    val port = args.lift(1).flatMap(_.toIntOption).getOrElse(8099)
    val server = Viz.replay(file, port)
    println(s"Replaying $file at ${server.url} (Ctrl-C to stop)")
    Viz.open(server.url)
    server.hold()
  }
}
