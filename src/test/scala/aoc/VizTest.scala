package aoc

import org.scalatest.funsuite.AnyFunSuite

class VizTest extends AnyFunSuite {

  private def json(s: Viz.Series): String = {
    val sb = new java.lang.StringBuilder
    s.json(sb)
    sb.toString
  }

  test("a short series keeps every value") {
    val s = new Viz.Series(8)
    (1 to 5).foreach(i => s.add(i, i * 10))
    assert(s.points.map(p => (p._1, p._2)) === (1 to 5).map(i => (i.toLong, i * 10.0)))
    assert(json(s) === "[[1,10],[2,20],[3,30],[4,40],[5,50]]")
  }

  test("a long series stays within its cap and keeps the extremes") {
    val s = new Viz.Series(8)
    (1 to 1000).foreach(i => s.add(i, if (i == 437) 1e6 else i.toDouble))
    val pts = s.points
    assert(pts.size <= 8)
    assert(pts.last._1 === 1000L) // the latest value is always there
    assert(pts.last._2 === 1000.0)
    assert(pts.map(_._4).max === 1e6) // the spike survives as a max
    assert(pts.map(_._3).min === 1.0) // and so does the first value, as a min
    assert(pts.map(_._1) === pts.map(_._1).sorted)
  }

  test("JSON has no NaN or infinities, and whole numbers lose their .0") {
    val s = new Viz.Series(8)
    s.add(1, Double.NaN)
    s.add(2, Double.PositiveInfinity)
    s.add(3, 2.5)
    s.add(4, 3)
    assert(json(s) === "[[1,null],[2,null],[3,2.5],[4,3]]")
  }

  test("metric calls are no-ops when recording is off") {
    Viz.Off.metric("queue", 3)
    Viz.Off.metric("best", 2.5)
  }
}

class VizPointsTest extends AnyFunSuite {
  import Viz.{LayerBase, PointsView, rasterise}

  private def text(cells: Array[Array[Char]]): Seq[String] =
    cells.toSeq.map(r => new String(r.map(c => if (c == ' ') '.' else ('a' + (c - LayerBase)).toChar)))

  test("points land in cells relative to the bounds, later layers on top") {
    val view = new PointsView
    val (cells, hl) = rasterise(Seq("rock" -> Seq(Point(-1, 5), Point(1, 5), Point(1, 6)), "sand" -> Seq(Point(1, 6))), Seq(Point(0, 5)), view)
    assert(text(cells) === Seq("aba".replace('b', '.'), "..b"))
    assert(hl.toSeq === Seq(1, 0))
    assert(view.layerNames.toSeq === Seq("rock", "sand"))
    assert(view.meta === "\"pts\":{\"layers\":[\"rock\",\"sand\"],\"o\":[-1,5],\"s\":1}")
  }

  test("bounds only grow, so the picture keeps its earlier extent") {
    val view = new PointsView
    rasterise(Seq("p" -> Seq((0, 0), (9, 4))), Nil, view)
    val (cells, _) = rasterise(Seq("p" -> Seq((5, 2))), Nil, view)
    assert(cells.length === 5)
    assert(cells.head.length === 10)
    assert(text(cells)(2) === ".....a....")
  }

  test("bounds grow with headroom, so steady growth changes shape rarely") {
    val view = new PointsView
    val shapes = (0 until 1000).map { h =>
      val (cells, _) = rasterise(Seq("tower" -> (0 to h).map(y => (0, -y))), Nil, view)
      cells.length
    }
    assert(shapes.distinct.size < 20) // not one per step
    assert(shapes.last >= 1000)
  }

  test("huge spreads are binned to stay under MaxCells") {
    val view = new PointsView
    val (cells, _) = rasterise(Seq("p" -> Seq((0L, 0L), (10000000L, 10000000L))), Nil, view)
    assert(cells.length.toLong * cells.head.length <= Viz.MaxCells)
    assert(view.scale > 1)
    assert(cells.head.head === LayerBase.toChar)
    assert(cells.last.last === LayerBase.toChar)
  }

  test("nothing to draw gives one empty cell") {
    val (cells, hl) = rasterise(Seq("p" -> Seq.empty[Point]), Nil, new PointsView)
    assert(cells.length === 1 && cells.head.toSeq === Seq(' '))
    assert(hl.isEmpty)
  }

  test("focus rides on the frames offered after it, and a section clears it") {
    val file = java.nio.file.Files.createTempFile("viz", ".jsonl")
    val r = new Viz.Recorder(file, 1, 1000, 0)
    try {
      val g = Array("ab".toCharArray, "cd".toCharArray)
      r.section("one")
      r.grid(g, "whole")
      r.focus(1, 1, 0, 0, cut = true)
      r.grid(g, "same cells, new focus") // a change of focus alone is still a frame
      r.focus(1, 0, 1, 1)
      r.grid(g, "flying")
      r.section("two")
      r.grid(g, "fresh")
      r.finish()
      val lines = Viz.readLines(file)
      assert(lines.size === 4)
      assert(!lines(0).contains("\"fc\""))
      assert(lines(1).contains("\"fc\":[0,0,1,1,1]")) // corners in either order; cut marked
      assert(lines(2).contains("\"fc\":[1,0,1,1]"))
      assert(!lines(3).contains("\"fc\""))
    } finally {
      r.stop()
      java.nio.file.Files.deleteIfExists(file)
    }
  }

  test("thinning copes with frames that change shape") {
    val file = java.nio.file.Files.createTempFile("viz", ".jsonl")
    val r = new Viz.Recorder(file, 0, 4, 0)
    try {
      r.section("growing")
      (0 until 40).foreach(i => r.points((0 to i).map(x => (x, x % 3)), label = s"step $i"))
      r.finish()
      val lines = Viz.readLines(file)
      assert(lines.size <= 5)
      // Every call grew the picture, so every frame kept is a keyframe, and the last shows all 40 points.
      assert(lines.forall(_.contains("\"rows\"")))
      assert(lines.last.contains("\"label\":\"step 39\""))
      val lastRows = "\"rows\":\\[([^\\]]*)\\]".r.findFirstMatchIn(lines.last).get.group(1)
      assert(lastRows.split("\",\"").map(_.length).max >= 40)
    } finally {
      r.stop()
      java.nio.file.Files.deleteIfExists(file)
    }
  }
}

class VizGraphTest extends AnyFunSuite {
  private def record(body: Viz => Unit): (Seq[String], Option[String]) = {
    val file = java.nio.file.Files.createTempFile("viz", ".jsonl")
    val r = new Viz.Recorder(file, 1, 1000, 0)
    try {
      r.section("g")
      body(r)
      r.finish()
      val all = Viz.readLines(file)
      val graphs = r.graphs(-1).map(_._2)
      (all, graphs)
    } finally {
      r.stop()
      java.nio.file.Files.deleteIfExists(file)
    }
  }

  test("nodes do nothing before a graph is described") {
    val (lines, graphs) = record(_.nodes(Map("a" -> "seen")))
    assert(lines.isEmpty)
    assert(graphs === Some("[]"))
  }

  test("the structure is written once, nodes from edges are added, and frames hold one cell per node") {
    val (lines, graphs) = record { v =>
      v.graph(Seq("a", "b"), Seq("a" -> "b", "b" -> "c"), labels = Map("c" -> "exit"))
      v.nodes(Map("a" -> "visited", "b" -> "current"), label = "one", path = Seq("a", "b"))
      v.nodes(Map("a" -> "visited", "b" -> "visited", "c" -> "current", "zz" -> "ignored"), path = Seq("a", "b", "c"))
    }
    val structure = """{"section":"g","nodes":["a","b","c"],"labels":[null,null,"exit"],"edges":[[0,1],[1,2]],"directed":false}"""
    assert(graphs === Some(s"[$structure]"))
    assert(lines.last === s"""{"graph":$structure}""")
    val frames = lines.filterNot(_.startsWith("{\"graph\""))
    assert(frames.size === 2)
    // Keyframe: states numbered as first seen, U+0100 + index per node.
    assert(frames(0).contains("\"rows\":[\"Āā \"]"))
    assert(frames(0).contains("\"graph\":{\"states\":[\"visited\",\"current\"]}"))
    assert(frames(0).contains("\"hl\":[[0,0],[1,0]]"))
    // Second frame: no new state names, so a delta: b becomes visited, c current. The path keeps its order.
    assert(frames(1).contains("\"d\":[[1,0,\"Ā\"],[2,0,\"ā\"]]"))
    assert(frames(1).contains("\"hl\":[[0,0],[1,0],[2,0]]"))
  }

  test("a new state name forces a keyframe carrying the longer list") {
    val (lines, _) = record { v =>
      v.graph(Seq("a", "b"), Nil)
      v.nodes(Map("a" -> "x"))
      v.nodes(Map("a" -> "x", "b" -> "y"))
    }
    val frames = lines.filterNot(_.startsWith("{\"graph\""))
    assert(frames.forall(_.contains("\"rows\"")))
    assert(frames(1).contains("\"states\":[\"x\",\"y\"]"))
  }
}

class VizFileTest extends AnyFunSuite {
  import java.net.URI
  import java.net.http.{HttpClient, HttpRequest, HttpResponse}
  import java.nio.charset.StandardCharsets
  import java.nio.file.Files

  private def recordTo(file: java.nio.file.Path): Unit = {
    val r = new Viz.Recorder(file, 1, 1000, 0)
    try {
      r.section("s")
      (0 until 5).foreach(i => r.lines(Seq("#" * 600, "." * i), label = s"frame $i"))
      r.metric("m", 1)
      r.finish()
    } finally r.stop()
  }

  test("recordings are gzipped, read back, and replace an old plain file") {
    val dir = Files.createTempDirectory("viz")
    val gz = dir.resolve("x.jsonl.gz")
    Files.writeString(dir.resolve("x.jsonl"), "stale")
    try {
      recordTo(gz)
      val bytes = Files.readAllBytes(gz)
      assert((bytes(0) & 0xff) === 0x1f && (bytes(1) & 0xff) === 0x8b)
      val lines = Viz.readLines(gz)
      assert(lines.count(_.contains("\"label\":\"frame ")) === 5)
      assert(lines.exists(_.startsWith(Viz.MetricsPrefix)))
      assert(!Files.exists(dir.resolve("x.jsonl")))
    } finally {
      Files.deleteIfExists(gz)
      Files.deleteIfExists(dir.resolve("x.jsonl"))
      Files.delete(dir)
    }
  }

  test("plain recordings still read") {
    val file = Files.createTempFile("viz", ".jsonl")
    try {
      Files.writeString(file, "{\"a\":1}\n\n{\"b\":2}\n", StandardCharsets.UTF_8)
      assert(Viz.readLines(file) === Vector("{\"a\":1}", "{\"b\":2}"))
    } finally Files.deleteIfExists(file)
  }

  test("the server gzips frames for clients that accept it") {
    val file = Files.createTempFile("viz", ".jsonl.gz")
    recordTo(file)
    val server = Viz.replay(file, 0)
    try {
      val client = HttpClient.newHttpClient()
      def get(gzip: Boolean) = {
        val b = HttpRequest.newBuilder(URI.create(server.url + "frames?from=0"))
        if (gzip) b.header("Accept-Encoding", "gzip")
        client.send(b.build(), HttpResponse.BodyHandlers.ofByteArray())
      }
      val plain = get(gzip = false)
      assert(!plain.headers().firstValue("Content-Encoding").isPresent)
      val text = new String(plain.body(), StandardCharsets.UTF_8)
      assert(text.contains("\"total\":5"))
      val zipped = get(gzip = true)
      assert(zipped.headers().firstValue("Content-Encoding").orElse("") === "gzip")
      assert(zipped.body().length < plain.body().length)
      val unzipped = new String(new java.util.zip.GZIPInputStream(new java.io.ByteArrayInputStream(zipped.body())).readAllBytes(), StandardCharsets.UTF_8)
      assert(unzipped === text)
    } finally {
      server.stop()
      Files.deleteIfExists(file)
    }
  }
}

class VizBarsRingTest extends AnyFunSuite {
  private def record(every: Int, budget: Int)(body: Viz => Unit): Seq[String] = {
    val file = java.nio.file.Files.createTempFile("viz", ".jsonl")
    val r = new Viz.Recorder(file, every, budget, 0)
    try {
      r.section("s")
      body(r)
      r.finish()
      Viz.readLines(file)
    } finally {
      r.stop()
      java.nio.file.Files.deleteIfExists(file)
    }
  }

  test("bars are carried whole on every frame, with highlighted indices") {
    val lines = record(1, 1000) { v =>
      v.bars(Seq("a" -> 1, "b" -> 2.5, "c" -> 0), label = "one", highlight = Seq("b"))
      v.bars(Seq("a" -> 3, "b" -> 2.5, "c" -> 1e12), label = "two")
    }
    assert(lines.size === 2)
    assert(lines(0).contains("\"x\":{\"bars\":{\"names\":[\"a\",\"b\",\"c\"],\"values\":[1,2.5,0],\"hl\":[1],\"total\":3}}"))
    // The second frame is a delta (its single blank cell didn't change) but still has the full bars.
    assert(lines(1).contains("\"d\":[]") && lines(1).contains("\"values\":[3,2.5,1000000000000]"))
  }

  test("unchanged bars make no new frame") {
    val lines = record(1, 1000) { v => (1 to 3).foreach(_ => v.bars(Seq("a" -> 1), label = "same")) }
    assert(lines.size === 1)
  }

  test("a ring reads only what it draws, so an endless view is fine") {
    val lines = record(1, 1000) { v =>
      v.ring(Iterator.from(7).to(LazyList), label = "big", highlight = Seq(0, 3, 500), total = 1000000)
    }
    val line = lines.head
    assert(line.contains("\"items\":[\"7\",\"8\",\"9\""))
    val items = line.indexOf("\"items\"")
    assert("\"[0-9]+\"".r.findAllIn(line.substring(items, line.indexOf("]", items))).size === Viz.RingShown)
    assert(line.contains("\"hl\":[0,3],\"total\":1000000"))
  }

  test("a ring stops at its total, so a view that loops round isn't drawn twice") {
    val circle = LazyList.continually(Seq(3, 8, 9)).flatten
    val line = record(1, 1000)(_.ring(circle, total = 3)).head
    assert(line.contains("\"items\":[\"3\",\"8\",\"9\"],\"hl\":[],\"total\":3"))
  }

  test("a table carries its values as strings, highlighted rows, and the listing") {
    val line = record(1, 1000)(_.table(Seq("a" -> 1, "pc" -> 3L, "out" -> "4,2"), highlight = Seq("pc"), listing = Seq("inc a", "jnz a 2"), at = 1)).head
    assert(line.contains("\"x\":{\"table\":{\"keys\":[\"a\",\"pc\",\"out\"],\"values\":[\"1\",\"3\",\"4,2\"],\"hl\":[1],\"listing\":[\"inc a\",\"jnz a 2\"],\"at\":1}}"))
  }

  test("a table with no listing leaves it out") {
    val line = record(1, 1000)(_.table(Seq("a" -> 1))).head
    assert(line.contains("\"table\":{\"keys\":[\"a\"],\"values\":[\"1\"],\"hl\":[]}}"))
  }

  test("ranges carry each row's intervals, totals, highlight and domain") {
    val line = record(1, 1000)(_.ranges(Seq("rules" -> Seq((0L, 5L), (9L, 4294967295L)), "gaps" -> Nil), highlight = Seq("gaps"), domain = Some((0L, 4294967295L)))).head
    assert(line.contains("\"x\":{\"ranges\":{\"names\":[\"rules\",\"gaps\"],\"rows\":[[0,5,9,4294967295],[]],\"totals\":[2,0],\"hl\":[1],\"domain\":[0,4294967295]}}"))
  }

  test("a long ranges row is cut short but its total is kept") {
    val line = record(1, 1000)(_.ranges(Seq("many" -> (0L until 5000L).map(i => (2 * i, 2 * i))))).head
    assert(line.contains(s"\"totals\":[5000]"))
    assert(line.contains(s",${2 * (Viz.RangesShown - 1)},${2 * (Viz.RangesShown - 1)}]"))
  }

  test("shapes are written compactly, with layers numbered as first seen") {
    import Viz.Shape._
    val line = record(1, 1000)(_.shapes(Seq(Poly(Seq((0, 0), (4, 0), (4, 3)), "lagoon"), Rect(1, 1, 2, 2.5, "best"), Diamond(5, 5, 2, "lagoon"), Line(0, 1, 2, 3), Dot(7, 8, "best")), highlight = Seq("best"))).head
    assert(line.contains("\"x\":{\"shapes\":{\"layers\":[\"lagoon\",\"best\",\"\"],\"items\":[[\"p\",0,1,0,0,4,0,4,3],[\"r\",1,1,1,2,2.5],[\"d\",0,5,5,2],[\"l\",2,0,1,2,3],[\"o\",1,7,8]],\"hl\":[\"best\"]}}"))
  }

  test("a backdrop is written once, as side data for its section") {
    val lines = record(1, 1000) { v =>
      v.backdrop(Seq(Viz.Shape.Dot(1, 2, "sensor")))
      (1 to 3).foreach(i => v.shapes(Seq(Viz.Shape.Line(0, 0, i, 0, "scan")), label = s"$i"))
    }
    val side = lines.filter(_.startsWith(Viz.GraphPrefix))
    assert(side === Seq("{\"graph\":{\"section\":\"s\",\"backdrop\":{\"layers\":[\"sensor\"],\"items\":[[\"o\",0,1,2]]}}}"))
    assert(lines.count(_.contains("sensor")) === 1)
  }

  test("panels ride on main frames and don't make frames of their own") {
    val lines = record(1, 1000) { v =>
      val regs = v.panel("registers")
      var a = 0
      regs.table(Seq("a" -> a))
      (1 to 3).foreach { i =>
        a = i
        regs.table(Seq("a" -> a)) // read when the next main frame is kept
        v.lines(Seq(i.toString), label = s"step $i")
      }
    }
    assert(lines.size === 3)
    (1 to 3).foreach(i => assert(lines(i - 1).contains(s"\"p\":{\"registers\":{\"table\":{\"keys\":[\"a\"],\"values\":[\"$i\"]")))
  }

  test("a frame that only changes a panel is still kept, and an unchanged one isn't") {
    val lines = record(1, 1000) { v =>
      Seq(1, 1, 2).foreach { n =>
        v.panel("count").bars(Seq("n" -> n))
        v.lines(Seq("same"), label = "same")
      }
    }
    assert(lines.size === 2)
    assert(lines(1).contains("\"values\":[2]"))
  }

  test("panels keep their order, and grids in panels are sent whole") {
    val line = record(1, 1000) { v =>
      v.panel("side").grid(Array("#.".toCharArray, ".#".toCharArray), highlight = Seq((1, 1)))
      v.panel("ring").ring(Seq(1, 2, 3))
      v.tick("panels only")
    }.head
    assert(line.contains("\"x\":{}"))
    assert(line.contains("\"p\":{\"side\":{\"grid\":{\"rows\":[\"#.\",\".#\"],\"hl\":[[1,1]]}},\"ring\":{\"ring\":"))
  }

  test("a section clears its panels") {
    val lines = record(1, 1000) { v =>
      v.panel("old").bars(Seq("n" -> 1))
      v.lines(Seq("a"))
      v.section("next")
      v.lines(Seq("b"))
    }
    assert(lines(0).contains("\"old\""))
    assert(!lines(1).contains("\"p\""))
  }

  test("a panel's backdrop is side data marked with the panel") {
    val lines = record(1, 1000) { v =>
      v.panel("map").backdrop(Seq(Viz.Shape.Dot(1, 2)))
      v.panel("map").shapes(Seq(Viz.Shape.Dot(3, 4)))
      v.tick()
    }
    assert(lines.exists(_ == "{\"graph\":{\"section\":\"s\",\"panel\":\"map\",\"backdrop\":{\"layers\":[\"\"],\"items\":[[\"o\",0,1,2]]}}}"))
  }

  test("panels refuse pictures that only the main view can draw") {
    record(1, 1000) { v =>
      intercept[UnsupportedOperationException](v.panel("p").points(Seq((1, 2))))
      intercept[UnsupportedOperationException](v.panel("p").graph(Seq("a"), Nil))
    }
  }

  test("thinning keeps each kept frame's own bars") {
    val lines = record(0, 4) { v => (0 until 40).foreach(i => v.bars(Seq("i" -> i), label = s"step $i")) }
    assert(lines.size <= 5)
    lines.foreach { l =>
      val step = "\"label\":\"step ([0-9]+)\"".r.findFirstMatchIn(l).get.group(1)
      assert(l.contains(s"\"values\":[$step]"))
    }
  }

  private def marks(lines: Seq[String]) = lines.flatMap(l => "\"mk\":\"([^\"]*)\"".r.findFirstMatchIn(l).map(_.group(1)))
  private def grid(i: Int) = Array(i.toString.toCharArray)

  test("a bookmark records the latest state, even one sampling skipped") {
    val lines = record(10, 1000) { v =>
      (1 to 3).foreach(i => v.grid(grid(i), label = s"step $i"))
      v.mark("after three")
    }
    assert(lines.size === 1)
    assert(lines(0).contains("\"label\":\"step 3\""))
    assert(marks(lines) === Seq("after three"))
  }

  test("a bookmark makes a frame of its own even when nothing changed") {
    val lines = record(1, 1000) { v =>
      v.grid(grid(1), label = "one")
      v.mark("a")
      v.mark("b")
    }
    assert(lines.size === 3)
    assert(marks(lines) === Seq("a", "b"))
  }

  test("a bookmark before the first frame of a part does nothing") {
    val lines = record(1, 1000) { v => v.mark("early"); v.grid(grid(1)) }
    assert(marks(lines).isEmpty)
  }

  test("bookmarks on panels mark the main recording") {
    val lines = record(1, 1000) { v => v.tick(); v.panel("p").mark("from a panel") }
    assert(marks(lines) === Seq("from a panel"))
  }

  test("thinning keeps bookmarked frames") {
    val lines = record(0, 40) { v =>
      (1 to 400).foreach { i =>
        v.grid(grid(i), label = s"step $i")
        if (i % 50 == 0) v.mark(s"pass ${i / 50}")
      }
    }
    assert(lines.size <= 41)
    assert(marks(lines) === (1 to 8).map(n => s"pass $n"))
    lines.filter(_.contains("\"mk\"")).foreach { l =>
      val n = "\"mk\":\"pass ([0-9]+)\"".r.findFirstMatchIn(l).get.group(1).toInt
      assert(l.contains(s"\"label\":\"step ${n * 50}\""))
    }
  }

  test("a bookmark on every frame doesn't stop thinning") {
    val lines = record(0, 8) { v => (1 to 200).foreach { i => v.grid(grid(i)); v.mark(s"m$i") } }
    assert(lines.size <= 9)
    assert(marks(lines).nonEmpty)
  }
}
