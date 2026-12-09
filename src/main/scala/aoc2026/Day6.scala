package aoc2026

import aoc.NewDay

import scala.collection.mutable

class Day6 extends NewDay(2026, 6) {

  part(1) {
    test(
      """7-8
        |6-9,8
        |1-4,6
        |5-7,6,2
        |9-2,4
        |3-1
        |8-3""".stripMargin -> 6)
    execute { linkLines =>
      val ids = mutable.Set[Int]()
      val links = mutable.Set[(Int, Int)]()
      linkLines.foreach { link =>
        val Array(id, to) = link.split('-')
        val tos = to.split(',')
        ids += id.toInt
        ids ++= tos.map(_.toInt)
        tos.foreach { to =>
          links += ((id.toInt, to.toInt))
          links += ((to.toInt, id.toInt))
        }
      }
      val corners = ids.filter { x =>
        links.count { y => y._1 == x } == 2
      }
      val squareSize = Math.sqrt(ids.size).toInt
      viz.graph(ids.map(_.toString), links.filter(l => l._1 < l._2).map(l => l._1.toString -> l._2.toString))
      val reached = mutable.Map[Int, String]()
      def show(label: String, frontier: Iterable[Int] = Nil, here: Iterable[Int] = Nil): Unit =
        viz.nodes((reached ++ corners.map(_ -> "corner") ++ here.map(_ -> "visited") ++ frontier.map(_ -> "frontier"))
          .map { case (k, v) => k.toString -> v }, label = label)
      val stepsAway = corners.map { c =>
        var dist = 1
        val visited = mutable.Set[Int]()
        var toVisit = mutable.Set(c)
        while (toVisit.nonEmpty && dist < squareSize) {
          val next = links.filter { l => toVisit.contains(l._1) && !visited.contains(l._2) }
          visited ++= toVisit
          toVisit = next.map(_._2)
          dist = dist + 1
          show(s"from corner $c: distance $dist", toVisit, visited)
        }
        visited.foreach(v => reached.getOrElseUpdate(v, "reached"))
        toVisit
      }
      val sameDist = stepsAway.fold(ids)((a, b) => a.intersect(b))
      show("equidistant from every corner", here = Nil, frontier = sameDist)
      sameDist.head
    }
  }

  part(2) {
    execute { linkLines => {
      val ids = mutable.Set[Int]()
      val links = mutable.Set[(Int, Int)]()
      linkLines.foreach { link =>
        val Array(id, to) = link.split('-')
        val tos = to.split(',')
        ids += id.toInt
        ids ++= tos.map(_.toInt)
        tos.foreach { to =>
          links += ((id.toInt, to.toInt))
          links += ((to.toInt, id.toInt))
        }
      }

      val distance1Cache = mutable.Map[(Int, Int), Int]()
      val distance2Cache = mutable.Map[(Int, Int), Int]()
      val distance3Cache = mutable.Map[(Int, Int), Int]()

      def distance(from: Int, to: Int, cache: mutable.Map[(Int, Int), Int]): Int = {
        if (cache.contains((from, to))) {
          cache((from, to))
        } else {
          val visited = mutable.Set[Int](from)
          val toVisit = mutable.Queue((from, 0))
          var dist = Int.MaxValue
          while (toVisit.nonEmpty) {
            val nextPair = toVisit.dequeue()
            viz.metric("BFS queue", toVisit.size)
            viz.metric("visited", visited.size)
            val next = nextPair._1
            val gone = nextPair._2
            if (next == to) {
              dist = Math.min(dist, gone)
              toVisit.dequeueAll(_ => true)
            } else {
              val neighbours = links.filter(l => l._1 == next && !visited.contains(l._2))
              neighbours.foreach { n =>
                cache((from, n._2)) = gone + 1
              }
              toVisit.enqueueAll(neighbours.map(n => (n._2, gone + 1)))
              visited ++= neighbours.map(_._2)
            }
          }
          dist
        }
      }

      val uniqs = {
        var result = Map[Int, (Int, Int)]()
        ids.foreach { c =>
          val dc1 = distance(1, c, distance1Cache)
          val dc2 = distance(2, c, distance2Cache)
          val dc3 = distance(3, c, distance3Cache)
          val pts = mutable.Set[(Int, Int)]()
          (-31 to 89).foreach { x =>
            (-1 to 119).foreach { y =>
              if (Math.abs(x - 47) + Math.abs(y - 30) == dc1) {
                if (Math.abs(x - 29) + Math.abs(y - 59) == dc2) {
                  if (Math.abs(x - 56) + Math.abs(y - 35) == dc3) {
                    pts += ((x, y))
                  }
                }
              }
            }
          }
          if (pts.size == 1) {
            result += c -> pts.head
          }
        }
        result
      }

      val candidates = {
        val distance2026cache = mutable.Map[(Int, Int), Int]()
        var result = mutable.Set[(Int, Int)]()
        uniqs.foreach { u =>
          val cands = mutable.Set[(Int, Int)]()
          val d = distance(2026, u._1, distance2026cache)
          (-31 to 89).foreach { x =>
            (-1 to 119).foreach { y =>
              if (Math.abs(x - u._2._1) + Math.abs(y - u._2._2) == d) {
                cands += ((x, y))
              }
            }
          }
          if (result.isEmpty) {
            result ++= cands
          } else {
            result &= cands
          }
        }
        result
      }
      candidates.head.toString()
    }
    }
  }
}

object Day6Main extends Day6