package aoc2020

import aoc.NewDay
import Day24._

import scala.collection.mutable

class Day24 extends NewDay(2020, 24) {
  part(1) {
    execute { in =>
      val tiles = mutable.Set[Point]()
      in.foreach { l =>
        val p = toPoint(l)
        if (tiles.contains(p)) {
          tiles.remove(p)
        } else {
          tiles.add(p)
        }
        viz.layers(Seq("black" -> tiles.view.map(onScreen)), label = s"flipped ${l.take(30)}…: ${tiles.size} black", highlight = Seq(onScreen(p)))
      }
      tiles.size.toString
    }
  }

  part(2) {
    execute { in =>
      val blackTiles = mutable.Set[Point]()
      in.foreach { l =>
        val p = toPoint(l)
        if (blackTiles.contains(p)) {
          blackTiles.remove(p)
        } else {
          blackTiles.add(p)
        }
      }

      viz.layers(Seq("black" -> blackTiles.view.map(onScreen)), label = s"day 0: ${blackTiles.size} black")
      (1 to 100).foreach { day =>
        val positionsToCheck = blackTiles ++ blackTiles.flatMap(_.neighbours)
        val toFlipToWhite = mutable.Set[Point]()
        val toFlipToBlack = mutable.Set[Point]()
        positionsToCheck.foreach { p =>
          val blackNeighbours = p.neighbours.count(blackTiles.contains)
          if (blackTiles.contains(p)) {
            if (blackNeighbours == 0 || blackNeighbours > 2) {
              toFlipToWhite.add(p)
            }
          } else {
            if (blackNeighbours == 2) {
              toFlipToBlack.add(p)
            }
          }
        }
        toFlipToBlack.foreach { t =>
          blackTiles.add(t)
        }
        toFlipToWhite.foreach { t =>
          blackTiles.remove(t)
        }
        viz.metric("black tiles", blackTiles.size)
        viz.layers(Seq("black" -> blackTiles.view.map(onScreen)), label = s"day $day: ${blackTiles.size} black")
      }

      blackTiles.size.toString
    }
  }
}

object Day24Main extends Day24

object Day24 {
  case class Point(r: Int, g: Int, b: Int) {
    lazy val neighbours: Set[Point] = {
      Set(
        Point(r + 1, g - 1, b),
        Point(r + 1, g, b - 1),
        Point(r, g + 1, b - 1),
        Point(r - 1, g + 1, b),
        Point(r - 1, g, b + 1),
        Point(r, g - 1, b + 1),
      )
    }
  }


  /**
   * Cube coordinates onto a grid for drawing: east is two cells right, and each row
   * down shifts half a tile (one cell) and sits two cells lower, so the tiles form a
   * staggered hex lattice in roughly the right proportions (true rows are √3/2 of a
   * tile apart, i.e. 1.73 cells here).
   */
  def onScreen(p: Point): (Int, Int) = (2 * p.r + p.b, -2 * p.b)

  def toPoint(l: String): Point = {
    var r = 0
    var g = 0
    var b = 0
    var idx = 0
    while (idx <= l.length - 1) {
      if (l.charAt(idx) == 'e') {
        r = r + 1
        g = g - 1
      } else if (l.charAt(idx) == 'w') {
        r = r - 1
        g = g + 1
      } else if (l.charAt(idx) == 's') {
        idx = idx + 1
        if (l.charAt(idx) == 'e') {
          r = r + 1
          b = b - 1
        } else if (l.charAt(idx) == 'w') {
          g = g + 1
          b = b - 1
        }
      } else if (l.charAt(idx) == 'n') {
        idx = idx + 1
        if (l.charAt(idx) == 'e') {
          g = g - 1
          b = b + 1
        } else if (l.charAt(idx) == 'w') {
          r = r -1
          b = b + 1
        }
      }
      idx = idx + 1
    }
    Point(r, g, b)
  }
}
