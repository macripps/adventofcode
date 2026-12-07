package aoc2026

import aoc.NewDay
import com.microsoft.z3.{BoolExpr, Context, Expr, IntExpr, IntNum, RatNum, RealExpr, Solver, Status}

import scala.collection.mutable

class Day7 extends NewDay(2026, 7) {
  part(1) {
    test(
      """A is at 10606,13707
        |B is +17,-161 from A
        |C is -91,+60 from D
        |E is at 10379,13888
        |G is +0,-0 from H
        |SHOVEL is between F and C
        |F is at 9960,13817
        |D is between E and B""".stripMargin -> "10185,13797")
    execute { insts =>
      Day7Main.solve(insts, "SHOVEL")
    }
    part(2) {
      execute { insts =>
        Day7Main.solve(insts, "X")
      }
    }
  }
}

object Day7Main extends Day7 {
  case class P(x: RealExpr, y: RealExpr)

  def pt(ctx: Context, name: String) = P(ctx.mkRealConst(s"${name}_x"), ctx.mkRealConst(s"${name}_y"))

  def solve(insts: Array[String], search: String): String = {
    val n = new Context()
    var o = ""
    try {
      val s = n.mkSolver()

      val pts = mutable.Map[String, Day7Main.P]()
      insts.foreach {
        case s"$pt is at $x,$y" =>
          val z3pt = pts.getOrElseUpdate(pt, Day7Main.pt(n, pt))
          s.add(n.mkEq(z3pt.x, n.mkReal(x)))
          s.add(n.mkEq(z3pt.y, n.mkReal(y)))
        case s"$pt is $x,$y from $a" =>
          val z3pt1 = pts.getOrElseUpdate(pt, Day7Main.pt(n, pt))
          val z3pt2 = pts.getOrElseUpdate(a, Day7Main.pt(n, a))
          s.add(n.mkEq(z3pt1.x, n.mkAdd(z3pt2.x, n.mkReal(x))))
          s.add(n.mkEq(z3pt1.y, n.mkAdd(z3pt2.y, n.mkReal(y))))
        case s"$pt is between $a and $b" =>
          val z3pt1 = pts.getOrElseUpdate(pt, Day7Main.pt(n, pt))
          val z3pt2 = pts.getOrElseUpdate(a, Day7Main.pt(n, a))
          val z3pt3 = pts.getOrElseUpdate(b, Day7Main.pt(n, b))
          s.add(n.mkEq(z3pt1.x, n.mkDiv(n.mkAdd(z3pt2.x, z3pt3.x), n.mkReal(2))))
          s.add(n.mkEq(z3pt1.y, n.mkDiv(n.mkAdd(z3pt2.y, z3pt3.y), n.mkReal(2))))
      }
      s.check() match {
        case Status.SATISFIABLE =>
          val m = s.getModel
          val p = pts(search)
          val x = m.eval(p.x, true).asInstanceOf[RatNum]
          val y = m.eval(p.y, true).asInstanceOf[RatNum]
          o = s"$x,$y"
        case Status.UNSATISFIABLE =>
          println("Sad Face")
          s.getUnsatCore.foreach(c => println(insts(c.toString.drop(1).toInt)))
          o = ""
        case Status.UNKNOWN =>
          println("Question Mark")
          o = "Unknown"
      }
    } finally {
      n.close()
    }
    o
  }
}