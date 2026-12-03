package aoc2026

import aoc.NewDay

class Day1 extends NewDay(2026, 1) {
  part(1) {
    test(
      """57
        |57
        |55
        |57
        |76
        |78
        |57
        |45
        |43
        |78
        |43
        |76
        |43
        |78
        |57
        |45
        |57
        |76
        |43
        |43
        |76
        |""".stripMargin -> 186276L)
    execute { in =>
      val ns = in.map(_.toLong)
      val uniq = ns.toSet.toArray
      uniq.map { k => (k, ns.count(n => k == n)) }.sortBy(a => a._2).takeRight(3).map(_._1).product
    }
  }
  part(2) {
    test(
      """57
        |57
        |55
        |57
        |76
        |78
        |57
        |45
        |43
        |78
        |43
        |76
        |43
        |78
        |57
        |45
        |57
        |76
        |43
        |43
        |76
        |""".stripMargin -> 193050L)

    execute { in =>
      val ns = in.map(_.toLong)
      val uniq = ns.toSet.toArray
      uniq.map { k => (k, ns.count(n => k == n)) }.sortBy(a => a._2).take(3).map(_._1).product
    }
  }
}

object Day1Main extends Day1