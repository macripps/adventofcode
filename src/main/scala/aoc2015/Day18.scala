package aoc2015

import aoc.NewDay
import aoc2015.Day18._

class Day18 extends NewDay(2015, 18) {
  private[this] def showGeneration(generation: Int, grid: Array[Array[Char]], stuck: Boolean): Unit = {
    val lit = grid.map(_.count(_ == '#')).sum
    viz.metric("lights on", lit)
    val (w, h) = (grid(0).length - 1, grid.length - 1)
    viz.grid(grid, s"generation $generation: $lit on", if (stuck) Seq((0, 0), (w, 0), (0, h), (w, h)) else Nil)
  }

  part(1) {
    execute { in =>
      var grid = in.map(_.toCharArray)
      viz.grid(grid, "start")
      (1 to 100).foreach { generation =>
        val next = Array.ofDim[Char](grid.length, grid(0).length)

        grid.indices.foreach { y =>
          grid(y).indices.foreach { x =>
            val n = neighbours(grid, y, x)
            if ((grid(y)(x) == '#' && (n == 2 || n == 3)) || (grid(y)(x) == '.' && n == 3)) {
              next(y)(x) = '#'
            } else {
              next(y)(x) = '.'
            }
          }
        }

        grid = next
        showGeneration(generation, grid, stuck = false)
      }
      grid.map { r => r.count(c => c == '#') }.sum.toString
    }
  }

  part(2) {
    execute { in =>
      var grid = in.map(_.toCharArray)
      viz.grid(grid, "start")
      (1 to 100).foreach { generation =>
        val next = Array.ofDim[Char](grid.length, grid(0).length)

        grid.indices.foreach { y =>
          grid(y).indices.foreach { x =>
            val n = neighbours(grid, y, x)
            if ((grid(y)(x) == '#' && (n == 2 || n == 3)) || (grid(y)(x) == '.' && n == 3)) {
              next(y)(x) = '#'
            } else {
              next(y)(x) = '.'
            }
          }
        }

        next(0)(0) = '#'
        next(0)(next(0).length - 1) = '#'
        next(next.length - 1)(0) = '#'
        next(next.length - 1)(next(next.length - 1).length - 1) = '#'

        grid = next
        showGeneration(generation, grid, stuck = true)
      }
      println(grid.map(r => r.mkString("")).mkString("\n"))

      grid.map { r => r.count(c => c == '#') }.sum.toString
    }
  }
}

object Day18 {
  def neighbours(grid: Array[Array[Char]], y: Int, x: Int): Int = {
    var neighbours = 0
    (math.max(0, y - 1) to math.min(grid.length - 1, y + 1)).foreach { dy =>
      (math.max(0, x - 1) to math.min(grid(y).length - 1, x + 1)).foreach { dx =>
        if (!(dy == y && dx == x)) {
          if (grid(dy)(dx) == '#') {
            neighbours = neighbours + 1
          }
        }
      }
    }
    neighbours
  }
}

object Day18Main extends Day18
