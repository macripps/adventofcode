package aoc2026

import aoc.{DisjointSet, Elem, NewDay}
import aoc2026.Day9Main.{Blocked, ConnectionStatus, Forced, Free}

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

class Day9 extends NewDay(2026, 9) {
  part(1) {
    test(
      """F-7#F7
        |L.....
        |F..JF.
        |L..7..
        |F.....
        |L-J#LJ""".stripMargin -> 290521L)
    test(
      """...#..
        |......
        |F...F.
        |L..7..
        |......
        |...#..""".stripMargin -> 290521L)
    test(
      """F-7
        ||#|
        |L-J
        |""".stripMargin -> 50104L)
    test(
      """F7F-.....7
        ||||F..|L..
        |..||FJL-..
        |...LJF-..J
        |L..7#L..-7
        |F..JF-.F7|
        ||F7#L..|||
        ||||F...JLJ
        |||||..---7
        |LJLJL----J""".stripMargin -> 1853455L)
    execute { g =>
      val grid = g.map(_.toCharArray)
      // Fill in grid
      val damagedTraces = mutable.Set[(Int, Int)]()
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          if (grid(y)(x) == '.') {
            damagedTraces += ((x, y))
          }
        }
      }
      var madeChanges = true
      while (madeChanges) {
        madeChanges = false
        val changesToMake = mutable.Set[(Int, Int, Char)]()
        damagedTraces.foreach { case (x, y) =>
          val (canConnectLeft, canConnectRight, canConnectUp, canConnectDown) = findConnections(grid, damagedTraces, x, y)

          (canConnectLeft, canConnectRight, canConnectUp, canConnectDown) match {
            case (Blocked, Blocked, Free | Forced, Free | Forced) => changesToMake += ((x, y, '|'))
            case (Blocked, Free | Forced, Blocked, Free | Forced) => changesToMake += ((x, y, 'F'))
            case (Blocked, Free | Forced, Free | Forced, Blocked) => changesToMake += ((x, y, 'L'))
            case (Free | Forced, Blocked, Blocked, Free | Forced) => changesToMake += ((x, y, '7'))
            case (Free | Forced, Blocked, Free | Forced, Blocked) => changesToMake += ((x, y, 'J'))
            case (Free | Forced, Free | Forced, Blocked, Blocked) => changesToMake += ((x, y, '-'))
            case (Forced, Forced, Blocked | Free, Blocked | Free) => changesToMake += ((x, y, '-'))
            case (Forced, Blocked | Free, Forced, Blocked | Free) => changesToMake += ((x, y, 'J'))
            case (Forced, Blocked | Free, Blocked | Free, Forced) => changesToMake += ((x, y, '7'))
            case (Blocked | Free, Forced, Forced, Blocked | Free) => changesToMake += ((x, y, 'L'))
            case (Blocked | Free, Forced, Blocked | Free, Forced) => changesToMake += ((x, y, 'F'))
            case (Blocked | Free, Blocked | Free, Forced, Forced) => changesToMake += ((x, y, '|'))
            case _ => // Can't resolve
          }
        }
        madeChanges = changesToMake.nonEmpty
        changesToMake.foreach { case (x, y, c) =>
          damagedTraces -= ((x, y))
          grid(y)(x) = c
        }
        viz.grid(grid, s"${changesToMake.size} placed, ${damagedTraces.size} left", changesToMake.map { case (x, y, _) => (x, y) })
      }

      // Calculate cost
      var cost = 0L
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          cost = cost + (1 + (x * 1000) + y) * costOf(grid(y)(x))
        }
      }
      cost
    }
  }

  part(2) {
    test(
      """F-7#F7
        |L7|FJ|
        |FJLJFJ
        |L7F7L7
        |FJ|L7|
        |L-J#LJ""".stripMargin -> 662985L)
    test(
      """F-7#F7
        |L.....
        |F..JF.
        |L..7..
        |F.....
        |L-J#LJ""".stripMargin -> 662985L)
    test(
      """F7F-7F7F-7
        ||||FJ||L7|
        |||||FJL-J|
        ||LJLJF---J
        |L--7#L---7
        |F--JF-7F7|
        ||F7#L7||||
        ||||F7|LJLJ
        ||||||L---7
        |LJLJL----J""".stripMargin -> 2663193L)
    test(
      """F7F-.....7
        ||||F..|L..
        |..||FJL-..
        |...LJF-..J
        |L..7#L..-7
        |F..JF-.F7|
        ||F7#L..|||
        ||||F...JLJ
        |||||..---7
        |LJLJL----J""".stripMargin -> 2663193L)
    test(
      """..........
        |.|.F..|...
        |..|....-..
        |...L.F-..J
        |L...#...-.
        |.....-...|
        |..7#L..|..
        ||.........
        |..||..-.-.
        |..........""".stripMargin -> 2663193L)
    execute { g =>
      val grid = g.map(_.toCharArray)
      // Fill in grid
      val ds = new DisjointSet()
      val h = grid.length
      val w = grid(0).length
      val elems = Array.fill(h, w)(new Elem)
      elems.foreach(_.foreach(ds.makeSet))
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          val ch = grid(y)(x)
          if (leftConnectingTraces.contains(ch) && (x > 0)) {
            ds.union(elems(y)(x), elems(y)(x - 1))
          }
          if (rightConnectingTraces.contains(ch) && (x < grid(y).length - 1)) {
            ds.union(elems(y)(x), elems(y)(x + 1))
          }
          if (upConnectingTraces.contains(ch) && (y > 0)) {
            ds.union(elems(y)(x), elems(y - 1)(x))
          }
          if (downConnectingTraces.contains(ch) && (y < grid.length - 1)) {
            ds.union(elems(y)(x), elems(y + 1)(x))
          }
        }
      }

      viz.grid(grid, "start")
      var left = grid.map(_.count(_ == '.')).sum
      var placedThisPass = 0
      var madeChanges = true
      while (madeChanges) {
        madeChanges = false
        placedThisPass = 0

        grid.indices.foreach { y =>
          grid(y).indices.foreach { x =>
            if (grid(y)(x) == '.') {
              var leftBlocked = x <= 0 || rightNonConnectingTraces.contains(grid(y)(x - 1))
              var rightBlocked = x >= grid(y).length - 1 || leftNonConnectingTraces.contains(grid(y)(x + 1))
              var upBlocked = y <= 0 || downNonConnectingTraces.contains(grid(y - 1)(x))
              var downBlocked = y >= grid.length - 1 || upNonConnectingTraces.contains(grid(y + 1)(x))
              val leftConnected = x > 0 && rightConnectingTraces.contains(grid(y)(x - 1))
              val rightConnected = x < grid(y).length - 1 && leftConnectingTraces.contains(grid(y)(x + 1))
              val upConnected = y > 0 && downConnectingTraces.contains(grid(y - 1)(x))
              val downConnected = y < grid.length - 1 && upConnectingTraces.contains(grid(y + 1)(x))
              val leftFree = x > 0 && (grid(y)(x - 1) == '.' || leftConnected)
              val rightFree = x < grid(y).length - 1 && (grid(y)(x + 1) == '.' || rightConnected)
              val upFree = y > 0 && (grid(y - 1)(x) == '.' || upConnected)
              val downFree = y < grid.length - 1 && (grid(y + 1)(x) == '.' || downConnected)

              if (x > 0 && !leftBlocked && !leftConnected && ds.connected(elems(y)(x), elems(y)(x - 1))) leftBlocked = true
              if (x < grid(y).length - 1 && !rightBlocked && !rightConnected && ds.connected(elems(y)(x), elems(y)(x + 1))) rightBlocked = true
              if (y > 0 && !upBlocked && !upConnected && ds.connected(elems(y)(x), elems(y - 1)(x))) upBlocked = true
              if (y < grid.length - 1 && !downBlocked && !downConnected && ds.connected(elems(y)(x), elems(y + 1)(x))) downBlocked = true

              var n: Option[Char] = None

              if (leftBlocked && rightBlocked) n = Some('|')
              if (upBlocked && downBlocked) n = Some('-')

              if (leftBlocked && upBlocked && rightFree && downFree) n = Some('F')
              if (rightBlocked && upBlocked && leftFree && downFree) n = Some('7')
              if (leftBlocked && downBlocked && rightFree && upFree) n = Some('L')
              if (rightBlocked && downBlocked && leftFree && upFree) n = Some('J')

              if (leftBlocked && rightBlocked && upConnected && downFree) n = Some('|')
              if (leftBlocked && rightBlocked && upFree && downConnected) n = Some('|')
              if (upBlocked && downBlocked && leftConnected && rightFree) n = Some('-')
              if (upBlocked && downBlocked && leftFree && rightConnected) n = Some('-')

              if (rightConnected && downConnected) n = Some('F')
              if (leftConnected && downConnected) n = Some('7')
              if (rightConnected && upConnected) n = Some('L')
              if (leftConnected && upConnected) n = Some('J')

              if (upConnected && downConnected) n = Some('|')
              if (leftConnected && rightConnected) n = Some('-')

              if (n.isDefined) {
                madeChanges = true
                grid(y)(x) = n.get
                left -= 1
                placedThisPass += 1
                viz.metric("damaged traces left", left)
                viz.grid(grid, s"placed ${n.get} at $x,$y", Seq((x, y)))
                val ch = grid(y)(x)
                if (leftConnectingTraces.contains(ch) && (x > 0)) {
                  ds.union(elems(y)(x), elems(y)(x - 1))
                }
                if (rightConnectingTraces.contains(ch) && (x < grid(y).length - 1)) {
                  ds.union(elems(y)(x), elems(y)(x + 1))
                }
                if (upConnectingTraces.contains(ch) && (y > 0)) {
                  ds.union(elems(y)(x), elems(y - 1)(x))
                }
                if (downConnectingTraces.contains(ch) && (y < grid.length - 1)) {
                  ds.union(elems(y)(x), elems(y + 1)(x))
                }
              }
            }
          }
        }
        viz.metric("placed per pass", placedThisPass)
      }

      println(grid.map(_.mkString).mkString("\n"))

      // Calculate cost
      var cost = 0L
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          cost = cost + (1 + (x * 1000) + y) * costOf(grid(y)(x))
        }
      }
      cost
    }
  }

  private[this] val rightConnectingTraces = Set('F', '-', 'L')
  private[this] val rightNonConnectingTraces = Set('#', '7', '|', 'J')
  private[this] val leftConnectingTraces = Set('7', '-', 'J')
  private[this] val leftNonConnectingTraces = Set('#', 'F', '|', 'L')
  private[this] val downConnectingTraces = Set('F', '|', '7')
  private[this] val downNonConnectingTraces = Set('#', 'L', '-', 'J')
  private[this] val upConnectingTraces = Set('L', '|', 'J')
  private[this] val upNonConnectingTraces = Set('#', 'F', '-', '7')

  private[this] def findConnections(grid: Array[Array[Char]], damagedTraces: mutable.Set[(Int, Int)], x: Int, y: Int): (ConnectionStatus, ConnectionStatus, ConnectionStatus, ConnectionStatus) = {
    val canConnectLeft = if (x <= 0) {
      Blocked
    } else if (damagedTraces.contains((x - 1, y))) {
      Free
    } else if (rightConnectingTraces.contains(grid(y)(x - 1))) {
      Forced
    } else Blocked
    val canConnectRight = if (x >= grid(y).length - 1) {
      Blocked
    } else if (damagedTraces.contains((x + 1, y))) {
      Free
    } else if (leftConnectingTraces.contains(grid(y)(x + 1))) {
      Forced
    } else Blocked
    val canConnectUp = if (y <= 0) Blocked
    else if (damagedTraces.contains((x, y - 1))) Free
    else if (downConnectingTraces.contains(grid(y - 1)(x))) Forced
    else Blocked
    val canConnectDown = if (y >= grid.length - 1) Blocked
    else if (damagedTraces.contains((x, y + 1))) Free
    else if (upConnectingTraces.contains(grid(y + 1)(x))) Forced
    else Blocked
    (canConnectLeft, canConnectRight, canConnectUp, canConnectDown)
  }

  private[this] def costOf(c: Char): Long = {
    c match {
      case '#' => 0
      case '.' => 0
      case '|' => 2
      case '-' => 3
      case 'F' => 5
      case '7' => 7
      case 'L' => 11
      case 'J' => 13
    }
  }

}

object Day9Main extends Day9 {
  trait ConnectionStatus

  case object Blocked extends ConnectionStatus

  case object Free extends ConnectionStatus

  case object Forced extends ConnectionStatus
}
