package aoc2026

import aoc.NewDay

import scala.collection.mutable

class Day3 extends NewDay(2026, 3) {
  part(1) {
    test(
      """#...#
        |.....
        |.....
        |.....
        |#...#""".stripMargin -> 1)
    test(
      """.#..#
        |.....
        |.....
        |.#..#
        |.....""".stripMargin -> 1)
    test(
      """.....
        |.....
        |.##..
        |.##..
        |.....""".stripMargin -> 1)
    test(
      """#.###
        |.##.#
        |##.##
        |.#.#.
        |.##.#""".stripMargin -> 1)
    test(
      """#..#
        |.##.
        |.##.
        |#..#""".stripMargin -> 2)
    test(
      """#...#
        |.....
        |..#.#
        |.....
        |#.#.#""".stripMargin -> 2)
    test(
      """#...#..
        |.......
        |..#...#
        |.......
        |#...#..
        |.......
        |..#...#""".stripMargin -> 2)
    test(
      """.##..
        |.##.#
        |.....
        |#.##.
        |..##.""".stripMargin -> 2)
    test(
      """#.#.#
        |.....
        |#.#.#
        |.....
        |#.#.#""".stripMargin -> 5)
    test(
      """#####
        |#####
        |#####
        |#####
        |#####""".stripMargin -> 30)
    execute { g =>
      val grid = g.map(_.toCharArray)
      var squares = 0L
      grid.indices.foreach { r =>
        grid(r).indices.foreach { c =>
          if (grid(r)(c) == '#') {
            val maxSize = Math.min(grid(r).size - c, grid.size - r)
            (1 until maxSize).foreach { size =>
              if (grid(r + size)(c) == '#' && grid(r)(c + size) == '#' && grid(r + size)(c + size) == '#') {
                squares = squares + 1
              }
            }
          }
        }
      }
      squares
    }
  }
  part(2) {
    test(
      """#...#
        |.....
        |.....
        |.....
        |#...#""".stripMargin -> 1)
    test(
      """.#...
        |....#
        |.....
        |#....
        |...#.""".stripMargin -> 1)
    test(
      """..#..
        |.....
        |#...#
        |.....
        |..#..""".stripMargin -> 1)
    test(
      """....#..
        |.......
        |#......
        |.......
        |......#
        |.......
        |..#....""".stripMargin -> 1)
    test(
      """#..#..#
        |.......
        |.......
        |#..#..#
        |.......
        |.......
        |#..#..#""".stripMargin -> 6)
    test(
      """..#....
        |....#..
        |.#....#
        |...#...
        |#....#.
        |..#....
        |....#..""".stripMargin -> 6)
    test(
      """#.###
        |.##.#
        |##.##
        |.#.#.
        |.##.#""".stripMargin -> 5)
    test(
      """#######
        |#######
        |#######
        |#######
        |#######
        |#######
        |#######""".stripMargin -> 196)
    execute { g =>
      val grid = g.map(_.toCharArray)
      var squares = 0L
      val treeLocs = mutable.Buffer[(Int, Int)]()
      grid.indices.foreach { r =>
        grid(r).indices.foreach { c =>
          if (grid(r)(c) == '#') {
            treeLocs += ((r, c))
          }
        }
      }
      treeLocs.indices.foreach { idx =>
        val t1 = treeLocs(idx)
        val nextTs = treeLocs.filter(t => t._2 > t1._2 && t._1 >= t1._1)
        nextTs.foreach { t2 =>
          val dy = t2._1 - t1._1
          val dx = t2._2 - t1._2
          val vx2 = (dy, dx)
          val vx4 = (dx, -dy)
          val vx3 = (dy + dx, dx - dy)
          val t4 = (t1._1 + vx4._1, t1._2 + vx4._2)
          val t3 = (t1._1 + vx3._1, t1._2 + vx3._2)
          if (t3._1 >= 0 && t3._2 >= 0 && t4._1 >= 0 && t4._2 >= 0 && t3._1 < grid.length && t4._1 < grid.length && t3._2 < grid(t3._1).length && t4._2 < grid(t4._1).length && grid(t3._1)(t3._2) == '#' && grid(t4._1)(t4._2) == '#') {
            squares = squares + 1
          }
        }
      }
      squares
    }
  }
}

object Day3Main extends Day3
