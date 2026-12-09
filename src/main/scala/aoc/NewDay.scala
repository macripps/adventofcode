package aoc

import com.twitter.inject.app.App
import com.twitter.util.Duration
import io.opentelemetry.api.GlobalOpenTelemetry
import io.opentelemetry.api.common.Attributes
import io.opentelemetry.api.metrics.{DoubleGauge, LongGauge}
import io.opentelemetry.api.trace.{Span, StatusCode, Tracer}

import scala.util.control.NonFatal

abstract class NewDay(year: Int, day: Int) extends App with AdventDSL {
  val debug = flag("debug", false, "enable debug mode")
  val parts = flag("part", Seq(1,2), "parts to run")
  val vizOn = flag("viz", false, "record viz.grid(...) calls and show them in the browser")
  val vizPort = flag("viz.port", 8099, "port for the viz viewer (0 picks a free one)")
  val vizEvery = flag("viz.every", 0, "keep every Nth viz call; 0 keeps them all, thinning evenly to stay within -viz.frames")
  val vizFrames = flag("viz.frames", 10000, "most frames kept per part when -viz.every is 0")
  val vizHold = flag("viz.hold", true, "keep serving the viewer after the run finishes, until Ctrl-C")
  val vizOpen = flag("viz.open", true, "open the viewer in the browser")

  init {
    val telemetry = Telemetry.init(Attributes.of(Telemetry.Year, year.toString, Telemetry.Day, day.toString))
    onExit {
      telemetry.shutdown()
    }
  }

  // The default grace period is too short to flush telemetry in onExit.
  override def defaultCloseGracePeriod: Duration = Duration.fromSeconds(15)

  // Lazy so they are created after init has registered the SDK.
  private[this] lazy val tracer: Tracer = GlobalOpenTelemetry.get().getTracer("aoc")
  private[this] lazy val partDuration: DoubleGauge = GlobalOpenTelemetry.get().getMeter("aoc")
    .gaugeBuilder("aoc.part.duration")
    .setUnit("s")
    .setDescription("Wall-clock time of the latest run of each part's tests and execution")
    .build()
  private[this] lazy val testResults: LongGauge = GlobalOpenTelemetry.get().getMeter("aoc")
    .gaugeBuilder("aoc.part.tests")
    .ofLongs()
    .setDescription("Test cases passed and failed in the latest run of each part")
    .build()

  override private[aoc] def runTestCase(part: Int, inputs: Array[String]): Any = {
    parseArgs(Array.empty)
    debug.let(true) { executes(part)(inputs) }
  }

  /**
   * Where solutions send grids to visualise: `viz.grid(grid, highlight = Seq(pos))`.
   * Does nothing unless the day is run with `-viz`, and is always off during tests.
   */
  protected[this] def viz: Viz = currentViz
  private[this] var currentViz: Viz = Viz.Off

  /** The input split into groups at blank lines. */
  protected[this] def inputGroups(input: Array[String]): Iterable[Iterable[String]] = asGroupsSeparatedByBlankLines(input)

  override def run(): Unit = {
    val recorder = if (vizOn()) Some(Viz.record(year, day, vizPort(), vizEvery(), vizFrames())) else None
    recorder.foreach { r =>
      info(s"viz: ${r.url} (recording to ${r.path})")
      if (vizOpen()) Viz.open(r.url)
    }

    trace(s"${year}.${day}") {
      val input = trace("parse_input") {
        readFileToIterable("day" + day + ".input").toArray
      }

      runPart(1, input, recorder)
      runPart(2, input, recorder)
    }

    recorder.foreach { r =>
      r.finish()
      info(s"viz: recorded ${r.frameCount} frames to ${r.path}")
      if (vizHold()) {
        info(s"viz: still serving ${r.url}, press Ctrl-C to stop")
        r.hold()
      }
      r.stop()
    }
  }

  private[this] def runPart(part: Int, input: Array[String], recorder: Option[Viz.Recorder]): Unit = {
    trace(s"part_$part", Attributes.of(Telemetry.Part, Long.box(part.toLong))) {
      if (executes.contains(part) && parts().contains(part)) {
        val partSpan = Span.current()
        val testsPass = phase(part, "tests") {
          runTests(part)
        }

        if (testsPass) {
          val result = phase(part, "execute") {
            recorder.foreach { r =>
              r.section(s"$year day $day part $part")
              currentViz = r
            }
            try executes(part)(input)
            finally {
              recorder.foreach(_.flush())
              currentViz = Viz.Off
            }
          }
          partSpan.setAttribute(Telemetry.Answer, result.toString)
          info(String.format("%d.%d.%d: %s", year, day, part, result.toString))
        } else {
          partSpan.setStatus(StatusCode.ERROR, "tests failed")
        }
      }
    }
  }

  /** Traces one phase of a part and records how long it took. */
  private[this] def phase[T](part: Int, name: String)(f: => T): T = {
    val start = System.nanoTime()
    try {
      trace(name, Attributes.of(Telemetry.Part, Long.box(part.toLong), Telemetry.Phase, name))(f)
    } finally {
      partDuration.set(
        (System.nanoTime() - start) / 1e9,
        Attributes.of(Telemetry.Part, Long.box(part.toLong), Telemetry.Phase, name))
    }
  }

  private[this] def runTests(part: Int): Boolean = {
    !testCases.contains(part) || {
      var passed = 0L
      var failed = 0L
      try {
        debug.let(true) {
          testCases(part).zipWithIndex.forall { case ((inputs, expected), i) =>
            trace(s"testcase_$i") {
              val result = executes(part)(inputs)
              val testPass = result == expected
              val span = Span.current()
              span.setAttribute(Telemetry.Expected, String.valueOf(expected))
              span.setAttribute(Telemetry.Actual, String.valueOf(result))
              if (testPass) {
                passed += 1
              } else {
                failed += 1
                span.setStatus(StatusCode.ERROR, "unexpected result")
              }
              info(String.format("%d.%d.%d.T%d: %s/%s: %s", year, day, part, i, result, expected, if (testPass) {
                "✅"
              } else {
                "❌"
              }))
              testPass
            }
          }
        }
      } catch {
        case NonFatal(e) =>
          failed += 1
          throw e
      } finally {
        val base = Attributes.of(Telemetry.Part, Long.box(part.toLong))
        testResults.set(passed, base.toBuilder.put(Telemetry.Outcome, "pass").build())
        testResults.set(failed, base.toBuilder.put(Telemetry.Outcome, "fail").build())
      }
    }
  }

  /** Runs f in a span, marking the span as an error if f throws. */
  protected[this] def trace[T](name: String)(f: => T): T = trace(name, Attributes.empty())(f)

  // Private, and not a default argument on the method above: a default would make
  // trace(name) resolve to Logging.trace(msg), and a protected overload would put
  // OpenTelemetry types on every solution's compile classpath.
  private[this] def trace[T](name: String, attributes: Attributes)(f: => T): T = {
    val span = tracer.spanBuilder(name).setAllAttributes(attributes).startSpan()
    val scope = span.makeCurrent()
    try {
      f
    } catch {
      case NonFatal(e) =>
        span.recordException(e)
        span.setStatus(StatusCode.ERROR, String.valueOf(e.getMessage))
        throw e
    } finally {
      scope.close()
      span.end()
    }
  }
}
