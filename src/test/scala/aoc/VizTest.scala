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

  test("thinning copes with frames that change shape") {
    val file = java.nio.file.Files.createTempFile("viz", ".jsonl")
    val r = new Viz.Recorder(file, 0, 4, 0)
    try {
      r.section("growing")
      (0 until 40).foreach(i => r.points((0 to i).map(x => (x, x % 3)), label = s"step $i"))
      r.finish()
      val lines = java.nio.file.Files.readAllLines(file).toArray.map(_.toString).toSeq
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
      val all = java.nio.file.Files.readAllLines(file).toArray.map(_.toString).toSeq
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
