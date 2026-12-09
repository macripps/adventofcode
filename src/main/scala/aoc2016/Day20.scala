package aoc2016

import aoc.NewDay

import scala.collection.immutable.NumericRange

class Day20 extends NewDay(2016, 20) {
  part(1) {
    execute { in =>
      val ranges = in.map(x => {
        val a = x.split("-")
        Range.Long.inclusive(a(0).toLong, a(1).toLong, 1L)
      }).sortBy(x => x.start)
      var k = ranges.head
      ranges.indices.drop(1).foreach { i =>
        k = extend(k, ranges(i))
        viz.ranges(Seq(
          "rules read" -> ranges.view.take(i + 1).map(r => (r.start, r.end)),
          "next rule" -> Seq((ranges(i).start, ranges(i).end)),
          "blocked from 0" -> Seq((k.start, k.end)),
        ), "extending the block that starts at 0", Seq("blocked from 0"), Day20.AllIps)
      }
      (1L + k.end).toString
    }
  }

  def extend(r1: NumericRange.Inclusive[Long], r2: NumericRange.Inclusive[Long]): NumericRange.Inclusive[Long] = {
    if (r1.contains(r2.start) || r2.contains(r1.end)) {
      Range.Long.inclusive(math.min(r1.start, r2.start), math.max(r1.end, r2.end), 1L)
    } else if (r2.start.asInstanceOf[Long] == 1L + r1.end) {
      Range.Long.inclusive(r1.start, r2.end, 1L)
    } else {
      r1
    }
  }

  part(2) {
    execute { in =>
      val mergedRanges = List.newBuilder[NumericRange.Inclusive[Long]]
      val ranges = in.map(x => {
        val a = x.split("-")
        Range.Long.inclusive(a(0).toLong, a(1).toLong, 1L)
      }).sortBy(x => x.start)
      var i = 1
      var r = ranges(0)
      while (i < ranges.length) {
        val k = ranges(i)
        viz.ranges({
          val merged = mergedRanges.result().map(m => (m.start, m.end))
          Seq(
            "rules read" -> ranges.view.take(i + 1).map(x => (x.start, x.end)),
            "next rule" -> Seq((k.start, k.end)),
            "current block" -> Seq((r.start, r.end)),
            "merged blocks" -> merged,
            "allowed" -> merged.zip(merged.drop(1) :+ (r.start, r.end)).collect { case ((_, e), (s, _)) if s > e + 1 => (e + 1, s - 1) },
          )
        }, s"rule $i of ${ranges.length}", Seq("allowed"), Day20.AllIps)
        if (k.start.asInstanceOf[Long] <= 1L + r.end) {
          r = Range.Long.inclusive(r.start, math.max(r.end, k.end), 1L)
        } else {
          mergedRanges.addOne(r)
          r = k
        }
        i = i + 1
      }
      mergedRanges.addOne(r)
      val merged = mergedRanges.result()
      var allowed = 0L
      merged.indices.drop(1).foreach { i =>
        allowed += (merged(i).start.asInstanceOf[Long] - 1L - merged(i - 1).end.asInstanceOf[Long])
      }

      allowed.toString
    }
  }
}

object Day20 {
  /** Every IPv4 address, as the axis for the firewall rules. */
  val AllIps: Option[(Long, Long)] = Some((0L, 4294967295L))
}

object Day20Main extends Day20
