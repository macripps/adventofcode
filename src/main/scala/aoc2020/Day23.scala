package aoc2020

import aoc.{NewDay, Viz}

class Day23 extends NewDay(2020, 23) {
  val fixedInput: Array[String] = "925176834".split("")

  val cups: Seq[Int] = fixedInput.map(_.toInt).toSeq
  val minCup: Int = cups.min

  part(1) {
    execute { _ =>
      val array = buildArray(cups)
      var current = array(array.indexOf(cups.head))
      (1 to 100).foreach { _ =>
        val item1 = array(current)
        val item2 = array(item1)
        val item3 = array(item2)
        val skip = array(item3)
        array(current) = skip

        var d = current - 1
        if (d == 0) d = array.length - 1
        while (item1 == d || item2 == d || item3 == d) {
          d = d - 1
          if (d == 0) d = array.length - 1
        }

        val n = array(d)
        array(d) = item1
        array(item3) = n

        showMove(array, current, item1, item2, item3, d)
        current = skip
      }

      val result = new StringBuilder()
      var out = array(1)
      while (out != 1) {
        result.append(out)
        out = array(out)
      }

      result.toString
    }
  }

  part(2) {
    execute { _ =>
      val array = buildArray(cups ++ Range.inclusive(10, 1_000_000))
      var current = array(array.indexOf(cups.head))
      (1 to 10_000_000).foreach { _ =>
        val item1 = array(current)
        val item2 = array(item1)
        val item3 = array(item2)
        val skip = array(item3)
        array(current) = skip

        var d = current - 1
        if (d == 0) d = array.length - 1
        while (item1 == d || item2 == d || item3 == d) {
          d = d - 1
          if (d == 0) d = array.length - 1
        }

        val n = array(d)
        array(d) = item1
        array(item3) = n

        showMove(array, current, item1, item2, item3, d)
        current = skip
      }

      val node1 = array(1)
      (node1.toLong * array(node1).toLong).toString
    }
  }

  /**
   * The circle read from the cup that just moved (lazily, through the next
   * pointers), with the three picked-up cups where they now sit.
   */
  private[this] def showMove(array: Array[Int], current: Int, a: Int, b: Int, c: Int, d: Int): Unit = {
    val circle = LazyList.iterate(current)(array(_))
    viz.panel("move").table(Seq("current" -> current, "picked up" -> s"$a $b $c", "destination" -> d, "next current" -> array(current)), highlight = Seq("picked up"))
    viz.ring(circle, s"from $current: picked up $a $b $c, put them after $d",
      highlight = Seq(a, b, c).view.map(x => circle.take(Viz.RingShown).indexOf(x)), total = array.length - 1)
  }

  def buildArray(value: Seq[Int]): Array[Int] = {
    val o = Array.ofDim[Int](value.length + 1)
    var current = value.head
    (value.tail :+ current).foreach { x =>
      o(current) = x
      current = x
    }

    o
  }
}

object Day23Main extends Day23
