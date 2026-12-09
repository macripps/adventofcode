package aoc2026

import aoc.NewDay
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
      val damagedTraces = mutable.Set[(Int, Int)]()
      var totalTraces = 0
      grid(0)(0) = 'F'
      grid.indices.foreach { y =>
        grid(y).indices.foreach { x =>
          if (grid(y)(x) == '.') {
            damagedTraces += ((x, y))
          }
          if (grid(y)(x) != '#') {
            totalTraces = totalTraces + 1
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
      }

      println(damagedTraces.size)

      val visited = Array.ofDim[Boolean](grid.length, grid(0).length)

      def exits(piece: Char, enterDir: (Int, Int)): Option[(Int, Int)] = {
        piece match {
          case '-' if (enterDir._1 == -1 || enterDir._1 == 1) => Some(enterDir)
          case '|' if (enterDir._2 == -1 || enterDir._2 == 1) => Some(enterDir)
          case 'F' if (enterDir._1 == -1 || enterDir._2 == -1) => Some((-enterDir._2, -enterDir._1))
          case 'L' if (enterDir._1 == -1 || enterDir._2 == 1) => Some((enterDir._2, enterDir._1))
          case '7' if (enterDir._1 == 1 || enterDir._2 == -1) => Some((enterDir._2, enterDir._1))
          case 'J' if (enterDir._1 == 1 || enterDir._2 == 1) => Some((-enterDir._2, -enterDir._1))
          case _ => None
        }
      }

      def go(pos: (Int, Int), dir: (Int, Int), totalSteps: Int): Boolean = {
        val next = (pos._1 + dir._1, pos._2 + dir._2)
        if (next._1 == 0 && next._2 == 0) totalSteps == totalTraces
        else if (next._2 < 0 || next._2 > grid.length - 1 || next._1 < 0 || next._1 > grid(next._2).length - 1) false
        else if (visited(next._2)(next._1)) false
        else if (grid(next._2)(next._1) == '#') false
        else {
          visited(next._2)(next._1) = true
          val prevCh = grid(next._2)(next._1)
          val res = prevCh match {
            case '.' =>
              Seq('-', '|', '7', 'F', 'J', 'L').exists { ch =>
                exits(ch, dir) match {
                  case Some(newDir) =>
                    grid(next._2)(next._1) = ch
                    go(next, newDir, totalSteps + 1) || {
                      grid(next._2)(next._1) = '.'
                      false
                    }
                  case None => false
                }
              }
            case ch =>
              val e = exits(ch, dir)
              if (e.isEmpty) false
              else go(next, e.get, totalSteps + 1)
          }
          if (!res) visited(next._2)(next._1) = false
          res
        }
      }
      var found = false
      val t= new Thread(null, () => { found = go((0,0), (1, 0), 1) }, "dfs", 1L << 30)
      t.start()
      t.join()

      println(grid.map(_.mkString).mkString("\n"))

      // Calculate cost
      if (found) {
        var cost = 0L
        grid.indices.foreach { y =>
          grid(y).indices.foreach { x =>
            cost = cost + (1 + (x * 1000) + y) * costOf(grid(y)(x))
          }
        }
        cost
      } else -1L
    }
  }

  private[this] val rightConnectingTraces = Set('F', '-', 'L')
  private[this] val leftConnectingTraces = Set('7', '-', 'J')
  private[this] val downConnectingTraces = Set('F', '|', '7')
  private[this] val upConnectingTraces = Set('L', '|', 'J')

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
