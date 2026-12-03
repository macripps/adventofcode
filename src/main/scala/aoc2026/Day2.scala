package aoc2026

import aoc.NewDay

class Day2 extends NewDay(2026, 2) {
  part(1) {
    test("obbvb" -> 16L)
    test("roygbv" -> 11L)
    test("vbgyor" -> 30L)
    test("vvvvvv" -> 35L)
    execute { progs =>
      val waypoints = "roygbv"
      val prog = progs.head
      var current = 0;
      var dist = 0L
      prog.foreach { p =>
        val next = waypoints.indexOf(p)
        if (next <= current) {
          dist += 6 + (next - current)
        } else {
          dist += next - current
        }
        current = next
      }
      dist
    }
  }

  part(2) {
    test("rybryb" -> 32L)
    test("vrvbvg" -> 33L)
    test("groovyyoyo" -> 55L)
    test("roygbvroygbvroygbv" -> 103L)
    execute { progs =>
      val waypoints = "roygbv"
      val prog = progs.head
      val rs = prog.count(_ == 'r')
      val os = prog.count(_ == 'o')
      val ys = prog.count(_ == 'y')
      val gs = prog.count(_ == 'g')
      val bs = prog.count(_ == 'b')
      val vs = prog.count(_ == 'v')
      val newProg = (0 until rs).map(_ => 'r').mkString +
        (0 until vs).map(_ => 'v').mkString +
        (0 until bs).map(_ => 'b').mkString +
        (0 until gs).map(_ => 'g').mkString +
        (0 until ys).map(_ => 'y').mkString +
        (0 until os).map(_ => 'o').mkString
      var current = 0;
      var dist = 0L
      newProg.foreach { p =>
        val next = waypoints.indexOf(p)
        if (next <= current) {
          dist += 6 + (next - current)
        } else {
          dist += next - current
        }
        current = next
      }
      dist
    }
  }
}

object Day2Main extends Day2
