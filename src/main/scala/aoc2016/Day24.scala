package aoc2016

import aoc.{NewDay, Point, Search}

import scala.collection.mutable

class Day24 extends NewDay(2016, 24) {
  part(1) {
    execute { in =>
      val grid = in.map(_.toCharArray)
      val locs = Map.newBuilder[Int, Point]
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          if (grid(y)(x) >= '0' && grid(y)(x) <= '7') {
            locs.addOne(grid(y)(x) - '0', Point(x, y))
          }
        }
      }
      val locations = locs.result()
      val ptDistances = Map.newBuilder[(Int, Int), Int]
      val paths = mutable.Map[(Int, Int), List[Point]]()
      locations.keys.toList.combinations(2).foreach { xs =>
        val start = locations(xs.head)
        val goal = locations(xs(1))
        val path = Search.AStar[Point](start, goal, x => x.neighbours.filter { p => grid(p.y)(p.x) != '#' }, x => x.manhattanDistanceTo(goal))
        ptDistances.addOne((xs.head, xs(1)), path.length - 1)
        ptDistances.addOne((xs(1), xs.head), path.length - 1)
        paths((xs.head, xs(1))) = path
        paths((xs(1), xs.head)) = path.reverse
        viz.grid(grid, s"shortest path ${xs.head} to ${xs(1)}: ${path.length - 1} steps", path.map(p => (p.x, p.y)))
      }
      viz.mark("all shortest paths found")
      val distances = ptDistances.result()
      var minDistance = Int.MaxValue
      (1 to locations.keys.max).permutations.foreach { order =>
        var thisDistance = 0
        val route = 0 +: order
        route.indices.dropRight(1).foreach { i =>
          thisDistance += distances(route(i), route(i+1))
        }
        if (thisDistance < minDistance) {
          viz.grid(grid, s"best route so far ${route.mkString("→")}: $thisDistance steps",
            route.indices.dropRight(1).flatMap(i => paths((route(i), route(i + 1)))).map(p => (p.x, p.y)))
          println(route.toString() + ": " + thisDistance)
          minDistance = thisDistance
        }
      }
      viz.mark(s"best route: $minDistance steps")
      minDistance.toString
    }
  }

  def allSurroundings(x: Int, y: Int, grid: Array[Array[Char]]): Int = Seq((x - 1, y - 1), (x, y - 1), (x + 1, y - 1), (x - 1, y), (x + 1, y), (x - 1, y + 1), (x, y + 1), (x + 1, y + 1)).map(c => grid(c._2)(c._1)).count(_ == '#')

  part(2) {
    execute { in =>
      val grid = in.map(_.toCharArray)
      val locs = Map.newBuilder[Int, Point]
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          if (grid(y)(x) >= '0' && grid(y)(x) <= '7') {
            locs.addOne(grid(y)(x) - '0', Point(x, y))
          }
        }
      }
      val locations = locs.result()
      val ptDistances = Map.newBuilder[(Int, Int), Int]
      val paths = mutable.Map[(Int, Int), List[Point]]()
      locations.keys.toList.combinations(2).foreach { xs =>
        val start = locations(xs.head)
        val goal = locations(xs(1))
        val path = Search.AStar[Point](start, goal, x => x.neighbours.filter { p => grid(p.y)(p.x) != '#' }, x => x.manhattanDistanceTo(goal))
        ptDistances.addOne((xs.head, xs(1)), path.length - 1)
        ptDistances.addOne((xs(1), xs.head), path.length - 1)
        paths((xs.head, xs(1))) = path
        paths((xs(1), xs.head)) = path.reverse
        viz.grid(grid, s"shortest path ${xs.head} to ${xs(1)}: ${path.length - 1} steps", path.map(p => (p.x, p.y)))
      }
      viz.mark("all shortest paths found")
      val distances = ptDistances.result()
      var minDistance = Int.MaxValue
      (1 to locations.keys.max).permutations.foreach { order =>
        var thisDistance = 0
        val route = 0 +: order :+ 0
        route.indices.dropRight(1).foreach { i =>
          thisDistance += distances(route(i), route(i+1))
        }
        if (thisDistance < minDistance) {
          viz.grid(grid, s"best route so far ${route.mkString("→")}: $thisDistance steps",
            route.indices.dropRight(1).flatMap(i => paths((route(i), route(i + 1)))).map(p => (p.x, p.y)))
          println(route.toString() + ": " + thisDistance)
          minDistance = thisDistance
        }
      }
      viz.mark(s"best route: $minDistance steps")
      minDistance.toString
    }
  }
}

object Day24Main extends Day24
