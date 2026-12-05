package aoc2026

import aoc.{NewDay, Search}

import scala.collection.mutable

class Day5 extends NewDay(2026, 5) {
  part(1) {
    test("[9] [*9] [/2] [1->9] [oct] [bksp]" -> 4268L)
    execute { buttons_ =>
      val buttons = buttons_.head.split(" ")
      var results = Set[String]("0")
      (1 to 3).map { presses =>
        results = pressButtons(results, buttons)
      }
      results.map(_.toLong).sum
    }
  }

  part(2) {
    test("[9] [*9] [/2] [1->9] [oct] [bksp]" -> 35332647L)

    execute { buttons_ =>
      val buttons = buttons_.head.split(" ")
      var results = Set[String]("0")
      var size = -1
      while (results.size != size) {
        size = results.size
        results = pressButtons(results, buttons)
      }
      results.map(_.toLong).sum
    }
  }

  def pressButtons(nums: Set[String], buttons: Array[String]): Set[String] = {
    val out = mutable.Set[String]()
    nums.foreach { num =>
      buttons.foreach { button =>
        out += pressButton(num, button)
      }
    }
    out.toSet
  }

  def pressButton(num: String, button: String): String = {
    val res = button.drop(1).dropRight(1) match {
      case x if x.matches("\\d") => {
        val n = if (num == "0") x else num + x
        if (n.length > 4) num else n
      }
      case "oct" => {
        val n = Integer.toOctalString(num.toInt)
        if (n.length > 4) num else n
      }
      case "bksp" => if (num.length == 1) "0" else num.dropRight(1)
      case s"*$x" => {
        val n = (num.toLong * x.toLong).toString
        if (n.length > 4) num else n
      }
      case s"/$x" => (num.toLong / x.toLong).toString
      case s"$x->$y" => num.replaceAll(x, y)
    }
    res
  }
}

object Day5Main extends Day5
