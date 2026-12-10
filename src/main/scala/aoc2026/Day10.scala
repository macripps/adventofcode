package aoc2026

import aoc.{NewDay, Search}

import scala.collection.mutable

class Day10 extends NewDay(2026, 10) {
  part(1) {
    test(
      """###################
        |#@#...#@....#@....#
        |#.#.#.#.###.#.#####
        |#...#.#.#.#.#.#...#
        |#.#####.#.#.#.#.#.#
        |#....S#...#S#...#S#
        |###################""".stripMargin -> 28)
    execute { gs =>
      val regions = inputGroups(gs)
      regions.zipWithIndex.map { case (g, region) =>
        val grid = g.map(_.toCharArray).toArray
        val walls = vizCells(grid, '#')
        // Find vertical block
        val ats = mutable.ArrayBuffer[((Int, Int), (Int, Int))]()
        var n = 1
        val gDim = grid(0).length
        while (n < grid(0).length) {
          val posAtX = n
          val posAtY = 1
          val posSX = n + grid.length - 3
          val posSY = grid.length - 2
          if (grid(posAtY)(posAtX) != '@') {
            println("ASSERTION FAILED (@): ", posAtX, posAtY)
            System.exit(1)
          }
          if (grid(posSY)(posSX) != 'S') {
            println("ASSERTION FAILED (S): ", posSX, posSY)
            System.exit(1)
          }
          ats += (((posAtX, posAtY), (posSX, posSY)))
          n += grid.length - 1
        }
        ats.map { case (start, end) =>
          val path = Search.AStarWorking[(Int, Int)](start, (g) => g == end, (p) => Seq((p._1 + 1, p._2), (p._1, p._2 + 1), (p._1 - 1, p._2), (p._1, p._2 - 1)).filter { c => c._2 >= 0 && c._2 <= end._2 && c._1 >= 0 && c._1 <= end._1 && grid(c._2)(c._1) != '#' }, _ => 1, p => Math.abs(p._1 - end._1) + Math.abs(p._2 - end._2))
          vizPath1(walls, region, start, end, path)
          path.length.toLong - 1
        }.sum
      }.product
    }
  }

  part(2) {
    test(
      """###################
        |#@#...#@....#@....#
        |#.#.#.#.###.#.#####
        |#...#.#.#.#.#.#...#
        |#.#####.#.#.#.#.#.#
        |#....S#...#S#...#S#
        |###################""".stripMargin -> 21L)
    test(
      """#########################
        |#@..#.#@....#@..#.#@....#
        |#.###.#.#####.#.#.#####.#
        |#.....#.#...#.#.#.#.#...#
        |#####.#.#.###.###.#.#.###
        |#....S#....S#....S#....S#
        |#########################""".stripMargin -> 16L)
    test(
      """#########################
        |#@..#...#@....#.#@......#
        |#.#.#.#.#.#####.#.#.#####
        |#.#...#.#.#.....#.#.....#
        |#.#######.#.###.#.#####.#
        |#...#...#.#...#.#.#...#.#
        |#.#.#.###.###.#.#.###.#.#
        |#.#....S#.....#S#...#..S#
        |#########################""".stripMargin -> 34L)
    execute { gs =>
      val regions = inputGroups(gs)
      regions.zipWithIndex.map { case (g, region) =>
        val grid = g.map(_.toCharArray).toArray
        val walls = vizCells(grid, '#')
        // Find vertical block
        val ats = mutable.ArrayBuffer[((Int, Int), (Int, Int))]()
        var n = 1
        while (n < grid(0).length) {
          val posAtX = n
          val posAtY = 1
          val posSX = n + grid.length - 3
          val posSY = grid.length - 2
          if (grid(posAtY)(posAtX) != '@') {
            println("ASSERTION FAILED (@): ", posAtX, posAtY)
            System.exit(1)
          }
          if (grid(posSY)(posSX) != 'S') {
            println("ASSERTION FAILED (S): ", posSX, posSY)
            System.exit(1)
          }
          ats += (((posAtX, posAtY), (posSX, posSY)))
          n += grid.length - 1
        }
        val distanceCache = Array.ofDim[Int](grid.length, grid(0).length)
        val visited = mutable.Set[(Int,Int)]()
        val toVisit = mutable.Queue[((Int,Int), Int)]().enqueueAll(ats.map { at => (at._2, 0) })
        while (toVisit.nonEmpty) {
          val n = toVisit.dequeue()
          visited += n._1
          distanceCache(n._1._2)(n._1._1) = n._2
          toVisit.enqueueAll(Seq((-1, 0),(0,-1),(1,0),(0,1)).filter { p =>
            !visited.contains((n._1._1+p._1,n._1._2+p._2)) && grid(n._1._2 + p._2)(n._1._1 + p._1) != '#'
          }.map { p =>
            ((n._1._1+p._1,n._1._2+p._2), n._2 + 1)
          })
        }
        vizField(grid, distanceCache, region)
        val path = Search.AStarWorking[mutable.ArrayBuffer[((Int, Int), (Int, Int))]](
          ats,
          (g) => g.forall { robot =>
            robot._1 == robot._2
          },
          (p) => {
            vizExpand(walls, distanceCache, region, p);
            Seq((1, 0), (0, 1), (-1, 0), (0, -1)).map { move =>
              p.map { robot =>
                val robotAt = robot._1
                val robotEnd = robot._2
                val newAtX = (robotAt._1 + move._1)
                val newAtY = (robotAt._2 + move._2)
                if (grid(newAtY)(newAtX) != '#') { // Valid move for this robot
                  ((newAtX, newAtY), robotEnd)
                } else {
                  (robotAt, robotEnd)
                }
              }
            }
          },
          _ => 1,
          p =>
            p.map { case robot =>
              distanceCache(robot._1._2)(robot._1._1)
            }.max
        )
        vizPath2(walls, distanceCache, region, path)
        path.length.toLong - 1
      }.product
    }
  }

  // ---- viz: draws nothing unless run with -viz (and -viz.tests for the examples) ----

  private[this] type Robot = ((Int, Int), (Int, Int)) // (at, end)

  private[this] def recording = viz ne aoc.Viz.Off

  private[this] def vizCells(grid: Array[Array[Char]], c: Char): Seq[(Int, Int)] =
    for (y <- grid.indices; x <- grid(y).indices if grid(y)(x) == c) yield (x, y)

  // Each robot's maze distance to its end, from the BFS; the heuristic is their max.
  private[this] def vizDists(dist: Array[Array[Int]], robots: Iterable[Robot]): Seq[Int] =
    robots.toSeq.map(r => dist(r._1._2)(r._1._1))

  private[this] def vizRobots(walls: Seq[(Int, Int)], robots: Iterable[Robot], label: String): Unit = {
    val (home, away) = robots.partition(r => r._1 == r._2)
    viz.layers(Seq("wall" -> walls, "end" -> robots.map(_._2), "robot" -> away.map(_._1), "robot on its end" -> home.map(_._1)), label = label)
  }

  private[this] def vizPath1(walls: Seq[(Int, Int)], region: Int, start: (Int, Int), end: (Int, Int), path: Seq[(Int, Int)]): Unit =
    if (recording) {
      viz.layers(Seq("wall" -> walls, "path" -> path, "start" -> Seq(start), "end" -> Seq(end)),
        label = s"region ${region + 1}: $start to $end in ${path.length - 1} steps")
      viz.mark(s"region ${region + 1}: robot at $start")
    }

  // The BFS's distance map before the search, last digit per open square ('#' for walls).
  private[this] def vizField(grid: Array[Array[Char]], dist: Array[Array[Int]], region: Int): Unit =
    if (recording) {
      val cells = Array.tabulate(grid.length, grid(0).length) { (y, x) =>
        if (grid(y)(x) == '#') '#' else ('0' + dist(y)(x) % 10).toChar
      }
      viz.grid(cells, s"region ${region + 1} · maze distance to the nearest end (last digit), max ${dist.flatten.max}")
      viz.mark(s"region ${region + 1}: distance map")
    }

  // One frame per state the search expands; the charts show the heuristic and robots home.
  private[this] var vizExpanded = 0

  private[this] def vizExpand(walls: Seq[(Int, Int)], dist: Array[Array[Int]], region: Int, p: Iterable[Robot]): Unit =
    if (recording) {
      vizExpanded += 1
      val ds = vizDists(dist, p)
      vizRobots(walls, p, s"region ${region + 1} · expanded $vizExpanded · maze distances ${ds.mkString(", ")} · h ${ds.max}")
      viz.metric("h (max maze distance)", ds.max)
      viz.metric("robots on their end", p.count(r => r._1 == r._2))
    }

  // The path the search returned, a frame per move. Bookmarks at the start, the
  // finish, and each move that changes which robots are on their ends.
  private[this] def vizPath2(walls: Seq[(Int, Int)], dist: Array[Array[Int]], region: Int, path: Seq[Iterable[Robot]]): Unit =
    if (recording) {
      vizExpanded = 0
      val moves = path.length - 1
      var lastOnEnd = Seq.empty[Int]
      path.indices.foreach { k =>
        val now = path(k).toSeq
        val ds = vizDists(dist, now)
        val left = moves - k // h may never be more than this
        val move = if (k == 0) "start" else {
          val prev = path(k - 1).toSeq
          prev.zip(now).collectFirst { case (a, b) if a._1 != b._1 => (b._1._1 - a._1._1, b._1._2 - a._1._2) } match {
            case Some((1, 0)) => "right"
            case Some((-1, 0)) => "left"
            case Some((0, 1)) => "down"
            case Some((0, -1)) => "up"
            case _ => "no robot moved"
          }
        }
        val onEnd = now.indices.filter(i => now(i)._1 == now(i)._2).map(_ + 1)
        vizRobots(walls, now, s"region ${region + 1} · path move $k of $moves: $move · maze distances ${ds.mkString(", ")} · h ${ds.max} ≤ $left left" +
          (if (ds.max > left) " ✗ OVERESTIMATE" else ""))
        if (k == 0 || k == moves || onEnd != lastOnEnd)
          viz.mark(s"region ${region + 1} move $k: $move · h ${ds.max}/$left" + (if (onEnd.nonEmpty) s" · on end: ${onEnd.mkString(", ")}" else " · none on end"))
        lastOnEnd = onEnd
      }
    }
}

object Day10Main extends Day10
