package aoc2017

import aoc.NewDay

import scala.collection.mutable

class Day21 extends NewDay(2017, 21) {
  import Day21._

  val start: Grid = Grid(Array(Array('.', '#', '.'), Array('.', '.', '#'), Array('#', '#', '#')))

  part(1) {
    execute { in =>
      result(in, 5)
    }
  }

  part(2) {
    execute { in =>
      result(in, 18)
    }
  }

  /**
   * The image split into blocks with a gap between each, then each block swapped
   * for its enhancement in turn (one frame per block while there are few enough).
   */
  private[this] def showRound(round: Int, split: Array[Array[Grid]], result: Array[Array[Grid]], dlt: Int): Unit = {
    val n = result.length
    val pitch = dlt + 1
    if (n * pitch > MaxShown) return
    val disp = Array.fill(n * pitch - 1, n * pitch - 1)(' ')
    def put(g: Grid, by: Int, bx: Int): Unit =
      g.contents.zipWithIndex.foreach { case (row, y) => row.zipWithIndex.foreach { case (c, x) => disp(by * pitch + y)(bx * pitch + x) = c } }
    for (y <- 0 until n; x <- 0 until n) put(split(y)(x), y, x)
    viz.grid(disp, s"round $round: split into ${n}×$n blocks of ${dlt - 1}")
    val perBlock = n * n <= 400
    for (y <- 0 until n; x <- 0 until n) {
      put(result(y)(x), y, x)
      if (perBlock) {
        val outline = (0 until dlt).flatMap(i => Seq((x * pitch + i, y * pitch), (x * pitch + i, y * pitch + dlt - 1), (x * pitch, y * pitch + i), (x * pitch + dlt - 1, y * pitch + i)))
        viz.grid(disp, s"round $round: enhanced block ${y * n + x + 1} of ${n * n}", outline.distinct)
      }
    }
    if (!perBlock) viz.grid(disp, s"round $round: all ${n * n} blocks enhanced")
  }

  def result(input: Array[String], its: Int): String = {
    val rules = mutable.Map[String, Grid]()
    var grid = start

    input.foreach { l =>
      val kv = l.split(" => ")
      val v = Grid(kv(1).split("/").map(x => x.toCharArray))
      val lines = kv(0).split("/").map(x => x.toCharArray)
      val grid = Grid(lines)

      rules.put(grid.singleLine, v)
      rules.put(grid.rotate.singleLine, v)
      rules.put(grid.rotate.rotate.singleLine, v)
      rules.put(grid.rotate.rotate.rotate.singleLine, v)
      rules.put(grid.flipH.singleLine, v)
      rules.put(grid.flipH.rotate.singleLine, v)
      rules.put(grid.flipV.singleLine, v)
      rules.put(grid.flipV.rotate.singleLine, v)
    }

    viz.grid(grid.contents, "start")
    (1 to its).foreach { round =>
      var newSize = 0
      var dlt = 0
      val split: Array[Array[Grid]] = if (grid.contents.length % 2 == 0) {
        newSize = grid.contents.length * 3 / 2
        dlt = 3
        grid.splitAt(2)
      } else {
        newSize = grid.contents.length * 4/ 3
        dlt = 4
        grid.splitAt(3)
      }

      val result = split.map { ys =>
        ys.map { xs =>
          rules(xs.singleLine)
        }
      }

      showRound(round, split, result, dlt)
      val nc = Array.ofDim[Char](newSize, newSize)

      result.indices.foreach { y =>
        result(y).indices.foreach { x =>
          ((dlt * y) until (dlt * (y + 1))).foreach { k =>
            ((dlt * x) until (dlt * (x + 1))).foreach { l =>
              nc(k)(l) = result(y)(x).contents(k-(dlt * y))(l-(dlt * x))
            }
          }
        }
      }

      grid = Grid(nc)
      viz.metric("lit pixels", grid.count)
      if (newSize <= MaxShown) {
        viz.grid(nc, s"round $round: ${newSize}×$newSize, ${grid.count} lit")
        viz.mark(s"round $round: ${newSize}×$newSize")
      }
    }

    grid.count.toString
  }
}

object Day21 {
  private val MaxShown = 1000
  case class Grid(contents: Array[Array[Char]]) {

    def rotate: Grid = {
      val rotatedContents = Array.ofDim[Char](contents.length, contents(0).length)
      contents.indices.foreach { y =>
        contents(y).indices.foreach { x =>
          rotatedContents(x)(contents.length - 1 - y) = contents(y)(x)
        }
      }
      Grid(rotatedContents)
    }

    def flipH: Grid = {
      Grid(contents.map(_.reverse))
    }

    def flipV: Grid = {
      Grid(contents.reverse)
    }

    def asBytes: String = contents.map(_.map(_.toInt).mkString("(", ",", ")")).mkString("\n")
    def singleLine: String = contents.map(_.mkString).mkString
    override def toString: String = contents.map(_.mkString).mkString("\n")

    def count: Int = contents.map(_.count(x => x == '#')).sum

    def splitAt(size: Int): Array[Array[Grid]] = {
      Range(0, contents.length, size).map { y =>
        Range(0, contents(y).length, size).map { x =>
          val g = Grid(contents.slice(y, y + size).map {
            _.slice(x, x + size)
          })
          g
        }.toArray
      }.toArray
    }
  }
}

object Day21Main extends Day21
