package aoc2025

import aoc.{NewDay, Point}
import aoc.Viz.Shape

import scala.collection.mutable

class Day9 extends NewDay(2025, 9) {

  part(1) {
    test("""7,1
           |11,1
           |11,7
           |9,7
           |9,5
           |2,5
           |2,3
           |7,3""".stripMargin -> 50L)
    execute { ls =>
      val pts = ls.map { l =>
        val Array(x,y) = l.split(',')
        Point(x.toInt, y.toInt)
      }
      viz.backdrop(pts.toSeq.map(p => Shape.Dot(p.x, p.y, "red tile")))
      var best: Shape = null
      var bestArea = 0L
      (0 until pts.length - 2).flatMap { p1 =>
        (p1+1 until pts.length).map { p2 =>
          val dx = math.abs(pts(p1).x - pts(p2).x) + 1
          val dy = math.abs(pts(p1).y - pts(p2).y) + 1
          val area = dx.toLong * dy.toLong
          val candidate = Day9.rect(pts(p1), pts(p2), "candidate")
          if (area > bestArea) { bestArea = area; best = Day9.rect(pts(p1), pts(p2), "largest so far") }
          val shown = best
          viz.shapes(Seq(candidate, shown), "", Seq("largest so far"))
          area
        }
      }.max
    }
  }

  part(2) {
    test("""7,1
           |11,1
           |11,7
           |9,7
           |9,5
           |2,5
           |2,3
           |7,3""".stripMargin -> 24L)
    execute { ls =>
      val pts = ls.map { l =>
        val Array(x,y) = l.split(',').map(_.toInt)
        Point(x, y)
      }
      val rectangles = mutable.LinkedHashSet[(Int,Int,Int,Int)]() // left,right,bottom,top
      pts.indices.foreach { pt1Idx =>
        val pt2Idx = (pt1Idx + 1) % pts.length
        val pt1 = pts(pt1Idx)
        val pt2 = pts(pt2Idx)
        rectangles.add((math.min(pt1.x, pt2.x), math.max(pt1.x, pt2.x), math.min(pt1.y, pt2.y), math.max(pt1.y, pt2.y)))
      }
      viz.backdrop(Seq(Shape.Poly(pts.toSeq.map(p => (p.x.toDouble, p.y.toDouble)), "red and green tiles")))
      var best: Shape = null
      var bestArea = 0L
      pts.flatMap { pt1 =>
        pts.map { pt2 =>
          // Rectangle from pt1 => pt2
          val minX = math.min(pt1.x, pt2.x)
          val maxX = math.max(pt1.x, pt2.x)
          val minY = math.min(pt1.y, pt2.y)
          val maxY = math.max(pt1.y, pt2.y)
          val size = if (rectangles.exists { case (rL, rR, rB, rT) =>
            (minX < rR && maxX > rL && minY < rT && maxY > rB)
          }) { 0L } else {
            (math.abs((pt2.x-pt1.x)).toLong + 1)*(math.abs(pt2.y-pt1.y).toLong + 1)
          }
          if (size > bestArea) { bestArea = size; best = Day9.rect(pt1, pt2, "largest inside so far") }
          val shown = best
          viz.shapes(Seq(Day9.rect(pt1, pt2, if (size > 0) "fits inside" else "crosses the edge")) ++ Option(shown), "", Seq("largest inside so far"))
          size
        }
      }.max
    }
  }
}

object Day9 {
  /** The tiles from one corner to the other, inclusive. */
  def rect(a: Point, b: Point, layer: String): Shape =
    Shape.Rect(math.min(a.x, b.x), math.min(a.y, b.y), math.max(a.x, b.x) + 1, math.max(a.y, b.y) + 1, layer)
}

object Day9Main extends Day9
