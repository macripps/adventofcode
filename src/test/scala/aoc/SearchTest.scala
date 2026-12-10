package aoc

import org.scalatest.funsuite.AnyFunSuite

import scala.collection.mutable

class SearchTest extends AnyFunSuite {
  type P = (Int, Int)

  /** A plain Dijkstra over the same grid, as the reference for the cheapest cost. */
  private def cheapest(w: Array[Array[Int]], start: P, end: P): Int = {
    val dist = mutable.Map(start -> 0)
    val q = mutable.PriorityQueue((0, start))(Ordering.by[(Int, P), Int](-_._1))
    while (q.nonEmpty) {
      val (d, p) = q.dequeue()
      if (p == end) return d
      if (d == dist(p)) neighbours(w)(p).foreach { n =>
        val nd = d + w(n._2)(n._1)
        if (nd < dist.getOrElse(n, Int.MaxValue)) { dist(n) = nd; q.enqueue((nd, n)) }
      }
    }
    -1
  }

  private def neighbours(w: Array[Array[Int]])(p: P): Seq[P] =
    Seq((p._1 + 1, p._2), (p._1 - 1, p._2), (p._1, p._2 + 1), (p._1, p._2 - 1))
      .filter { case (x, y) => y >= 0 && y < w.length && x >= 0 && x < w(y).length }

  private def cost(w: Array[Array[Int]], path: List[P]): Int = path.tail.map { case (x, y) => w(y)(x) }.sum

  private def grids = {
    val rnd = new scala.util.Random(10)
    Iterator.fill(300) {
      val (wd, ht) = (2 + rnd.nextInt(12), 2 + rnd.nextInt(12))
      Array.fill(ht, wd)(1 + rnd.nextInt(9))
    }
  }

  test("AStarWorking finds the cheapest path with no heuristic (Dijkstra)") {
    grids.foreach { w =>
      val end = (w(0).length - 1, w.length - 1)
      val path = Search.AStarWorking[P]((0, 0), _ == end, neighbours(w), p => w(p._2)(p._1), _ => 0)
      assert(path.head === ((0, 0)) && path.last === end)
      assert(cost(w, path) === cheapest(w, (0, 0), end))
    }
  }

  test("AStarWorking finds the cheapest path with an admissible heuristic") {
    grids.foreach { w =>
      val end = (w(0).length - 1, w.length - 1)
      val path = Search.AStarWorking[P]((0, 0), _ == end, neighbours(w), p => w(p._2)(p._1),
        p => Math.abs(p._1 - end._1) + Math.abs(p._2 - end._2)) // every step costs at least 1
      assert(cost(w, path) === cheapest(w, (0, 0), end))
    }
  }

  test("AStarWorking returns an empty path when the goal can't be reached") {
    assert(Search.AStarWorking[Int](0, _ == 99, n => if (n < 5) Seq(n + 1) else Nil, _ => 1, _ => 0).isEmpty)
  }
}
