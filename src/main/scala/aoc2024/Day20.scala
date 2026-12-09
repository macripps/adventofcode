package aoc2024

import aoc.{Direction, NewDay, Point, Search}

import scala.collection.mutable

class Day20 extends NewDay(2024, 20) {
  part(1) {
    execute { ls =>
      val grid = ls.map(_.toCharArray)
      val start = findInGrid(grid, 'S')
      val end = findInGrid(grid, 'E')
      val path = Search.AStarWorking[Point](start, g => g == end, p => p.neighbours.filter { c => grid(c.y)(c.x) != '#' }, _ => 1, c => c.manhattanDistanceTo(end)).toVector // indexed below; List lookups are linear

      var timeSaves = 0
      val cells = grid.map(_.clone())
      val saved = mutable.Map[Int, Int]().withDefaultValue(0)
      path.indices.foreach { i =>
        val pt = path(i)
        val exits = mutable.Buffer[Point]()
        Array(Direction.North, Direction.East, Direction.South, Direction.West).foreach { d =>
          val possibleJump = pt.go(d).go(d)
          val possibleSkip = path.indexOf(possibleJump) - 2
          if (possibleSkip >= i + 100) {
            timeSaves = timeSaves + 1
            exits += possibleJump
            saved(possibleSkip - i) += 1
          }
        }
        showStep(cells, pt, i, exits, timeSaves, saved)
      }
      timeSaves
    }
  }
  part(2) {
    test(
      """###############
        |#...#...#.....#
        |#.#.#.#.#.###.#
        |#S#...#.#.#...#
        |#######.#.#.###
        |#######.#.#...#
        |#######.#.###.#
        |###..E#...#...#
        |###.#######.###
        |#...###...#...#
        |#.#####.#.###.#
        |#.#...#.#.#...#
        |#.#.#.#.#.#.###
        |#...#...#...###
        |###############""".stripMargin -> 0)
    execute { ls =>
      val grid = ls.map(_.toCharArray)
      val start = findInGrid(grid, 'S')
      val end = findInGrid(grid, 'E')
      val path = Search.AStarWorking[Point](start, g => g == end, p => p.neighbours.filter { c => grid(c.y)(c.x) != '#' }, _ => 1, c => c.manhattanDistanceTo(end)).toVector // indexed below; List lookups are linear

      var timeSaves = 0
      val max = 100
      val cells = grid.map(_.clone())
      val saved = mutable.Map[Int, Int]().withDefaultValue(0)
      path.indices.dropRight(max).foreach { i =>
        val exits = mutable.Buffer[Point]()
        path.indices.drop(i + max).foreach { j =>
          if (path(i).manhattanDistanceTo(path(j)) <= 20) {
            if ((j - i) - path(i).manhattanDistanceTo(path(j)) >= max) {
              timeSaves = timeSaves + 1
              exits += path(j)
              saved((j - i) - path(i).manhattanDistanceTo(path(j))) += 1
            }
          }
        }
        showStep(cells, path(i), i, exits, timeSaves, saved)
      }
      timeSaves
    }
  }

  /**
   * The track with a trail behind the racer, and the cheat exits worth taking from
   * here; beside it, the cheats found so far by time saved, in buckets of 500.
   */
  private[this] def showStep(cells: Array[Array[Char]], pt: Point, i: Int, exits: Iterable[Point], total: Int, saved: collection.Map[Int, Int]): Unit = {
    cells(pt.y)(pt.x) = 'o'
    viz.metric("cheats worth taking", total)
    viz.panel("cheats by time saved").bars(
      saved.groupMapReduce(_._1 / 500)(_._2)(_ + _).toSeq.sorted.map { case (b, n) => s"${b * 500}+ ps" -> n.toDouble })
    viz.grid(cells, s"picosecond $i: ${exits.size} cheats from here, $total so far", (pt +: exits.toSeq).map(p => (p.x, p.y)))
  }

  private[this] def findInGrid(grid: Array[Array[Char]], ch: Char): Point = {
    grid.indices.find { c =>
      grid(c).indices.exists { r => grid(c)(r) == ch }
    }.flatMap { c =>
      grid(c).indices.find { r => grid(c)(r) == ch }.map { r =>
        Point(r, c)
      }
    }.get
  }
}

object Day20Main extends Day20
