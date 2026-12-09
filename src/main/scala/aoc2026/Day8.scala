package aoc2026

import aoc.NewDay

class Day8 extends NewDay(2026, 8) {
  part(1) {
    test(
      """Seed: abcde
        |Password start: 60
        |Password length: 8""".stripMargin -> "dceacbed")
    execute { is =>
      val Array(seed, start, len) = is.map {
        _.split(": ").drop(1).head
      }
      var N = 1
      var pass = seed
      while (pass.length < (start.toInt + len.toInt)) {
        val toAdd = pass.slice(N-1, N + N - 1)
        pass = pass + toAdd.reverse
        N = N + 1
      }
      pass.slice(start.toInt - 1, start.toInt + len.toInt - 1)
    }
  }

  part(2) {
    test("""Seed: abcde
           |Password start: 60
           |Password length: 8""".stripMargin -> "edebcaac")
    execute { is =>
      val Array(seed, start, len) = is.map {
        _.split(": ").drop(1).head
      }
      val iStart = start.toInt
      val bigN = BigInt("100000000000000") + iStart
      val iLen = len.toInt
      def collapsePosition(pIn: BigInt): Char = {
        var p = pIn

        def L(n: BigInt): BigInt = seed.length + (n * (n + 1)) / 2

        while (p >= seed.length) {
          val m = p - seed.length
          var N = BigInt((1 + 8 * m).bigInteger.sqrt()) + 1
          while (N * (N - 1) / 2 > m) {
            N = N - 1
          }
          while (N * (N + 1) / 2 < m) {
            N = N + 1
          }
          p = N * 2 - 2 - (p - L(N - 1))
        }
        seed(p.toInt)
      }
      var o = ""
      (0 until iLen).foreach { i =>
        o = o + collapsePosition(bigN + i - 1)
      }
      o
    }
  }
}

object Day8Main extends Day8