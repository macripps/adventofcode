package aoc2026

import aoc.NewDay

import java.math.BigInteger
import scala.collection.immutable.NumericRange
import scala.collection.mutable

class Day11 extends NewDay(2026, 11) {

  part(1) {
    test(
      """acc = acc + 48 if acc < 460
        |acc = 1538 - acc
        |acc = 2109 - acc if acc > 1055
        |acc = acc + 513
        |acc = acc + -8 if acc > 1554
        |acc = 3937 - acc
        |acc = 4773 - acc if acc > 2385
        |acc = acc + 1 if acc > 2380
        |acc = 4765 - acc if acc < 2382
        |acc = acc + -1 if acc < 2384
        |acc = 4769 - acc if acc < 2385
        |acc = acc + -359""".stripMargin -> 3545L)
    execute { program =>
      runProgram(program, 2026L)
    }
  }

  private[this] def runProgram(program: Array[String], accStart: Long) = {
    var acc = accStart
    program.foreach {
      case s"acc = acc + $d if acc > $c" => if (acc > c.toLong) acc = acc + d.toLong
      case s"acc = acc + $d if acc < $c" => if (acc < c.toLong) acc = acc + d.toLong
      case s"acc = acc + $d" => acc = acc + d.toLong
      case s"acc = $d - acc if acc > $c" => if (acc > c.toLong) acc = d.toLong - acc
      case s"acc = $d - acc if acc < $c" => if (acc < c.toLong) acc = d.toLong - acc
      case s"acc = $d - acc" => acc = d.toLong - acc
    }
    acc
  }

  /**
   * The backward set as a density strip (too many values to draw one by one),
   * with the program beside it and the line just undone marked.
   */
  private[this] def showDensity(ranges: Seq[(Long, Long)], program: Array[String], at: Int, label: String): Unit = {
    if (viz eq aoc.Viz.Off) return
    viz.metric("ranges", ranges.size)
    viz.panel("program").table(Seq(
      "ranges" -> ranges.size,
      "starting values" -> ranges.iterator.map(r => BigInt(r._2) - r._1 + 1).sum,
      "span" -> (if (ranges.isEmpty) 0 else BigInt(ranges.iterator.map(_._2).max) - ranges.iterator.map(_._1).min + 1),
    ), listing = program.toSeq, at = at)
    viz.bars(Day11.density(ranges, Day11.Bins), s"$label (fraction of each slice covered)")
  }

  part(2) {
    test(
      """acc = acc + 48 if acc < 460
        |acc = 1538 - acc
        |acc = 2109 - acc if acc > 1055
        |acc = acc + 513
        |acc = acc + -8 if acc > 1554
        |acc = 3937 - acc
        |acc = 4773 - acc if acc > 2385
        |acc = acc + 1 if acc > 2380
        |acc = 4765 - acc if acc < 2382
        |acc = acc + -1 if acc < 2384
        |acc = 4769 - acc if acc < 2385
        |acc = acc + -359""".stripMargin -> 40)
    execute { program =>
      var ranges = Seq[(Long, Long)]((2026L, 2026L))
      val reverse = program.reverse
      showDensity(ranges, program, program.length, "ending at 2026")
      reverse.zipWithIndex.foreach { case (inst, step) =>
        inst match {
          case s"acc = acc + $d if acc > $c" =>
            val cL = c.toLong
            val dL = d.toLong
            ranges = ranges.flatMap { r =>
              List(
                (r._1, Math.min(r._2, cL)), (Math.max(r._1 - dL, cL + 1), r._2 - dL)
              )
            }.filter { r => r._1 <= r._2 }
          case s"acc = acc + $d if acc < $c" =>
            val cL = c.toLong
            val dL = d.toLong
            ranges = ranges.flatMap { r =>
              List(
                (Math.max(r._1, cL), r._2), (r._1 - dL, Math.min(r._2 - dL, cL - 1))
              )
            }.filter { r => r._1 <= r._2 }
          case s"acc = acc + $d" =>
            val dL = d.toLong
            ranges = ranges.map { r =>
              (
                r._1 - dL, r._2 - dL
              )
            }
          case s"acc = $d - acc if acc > $c" =>
            val cL = c.toLong
            val dL = d.toLong
            ranges = ranges.flatMap { r =>
              List(
                (r._1, Math.min(r._2, cL)), (Math.max(dL - r._2, cL + 1), dL - r._1)
              )
            }.filter { r => r._1 <= r._2 }
          case s"acc = $d - acc if acc < $c" =>
            val cL = c.toLong
            val dL = d.toLong
            ranges = ranges.flatMap { r =>
              List(
                (Math.max(r._1, cL), r._2), (dL - r._2, Math.min(dL - r._1, cL - 1))
              )
            }.filter { r => r._1 <= r._2 }
          case s"acc = $d - acc" =>
            val dL = d.toLong
            ranges = ranges.map { r =>
              (
                dL - r._2, dL - r._1
              )
            }
        }
        // Merge overlapping ranges
        val newRanges = mutable.Stack[(Long,Long)]()
        ranges.sortBy(_._1).foreach { r =>
          if (newRanges.isEmpty) {
            newRanges.push(r)
          } else {
            val lastAdded = newRanges.pop
            if (r._1 <= lastAdded._2 + 1) {
              newRanges.push((lastAdded._1, Math.max(lastAdded._2, r._2)))
            } else {
              newRanges.push(lastAdded)
              newRanges.push(r)
            }
          }
        }
        ranges = newRanges.toList
        showDensity(ranges, program, program.length - 1 - step, s"undid line ${program.length - step}: $inst")
      }
      viz.flush()
      ranges.map(r => r._2 - r._1 + 1L).sum
    }
  }
}

object Day11 {
  /** Rows in the density strip: few enough that each row keeps its label. */
  val Bins = 100

  /**
   * What fraction of each of `bins` equal slices of the disjoint `ranges`'
   * overall span they cover (in any order), named by the slice's first value.
   * Disjoint ranges touch at most ranges + bins slices in all.
   */
  def density(ranges: Seq[(Long, Long)], bins: Int): Seq[(String, Double)] = {
    if (ranges.isEmpty) return Nil
    val lo = ranges.iterator.map(_._1).min
    val hi = ranges.iterator.map(_._2).max
    val span = BigInt(hi) - lo + 1
    val n = span.min(bins).toInt
    val width = ((span + n - 1) / n).toLong
    val counts = new Array[Double](n)
    ranges.foreach { case (a, b) =>
      var bin = ((a - lo) / width).toInt
      var from = a
      while (from <= b) {
        val binEnd = lo + (bin + 1) * width - 1
        val to = math.min(b, binEnd)
        counts(bin) += (to - from + 1).toDouble
        from = to + 1
        bin += 1
      }
    }
    counts.indices.map(i => f"${(lo + i * width).toDouble}%.3e" -> counts(i) / width)
  }
}

object Day11Main extends Day11