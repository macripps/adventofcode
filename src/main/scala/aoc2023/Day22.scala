package aoc2023

import aoc.{NewDay, Point3}

import scala.collection.mutable

class Day22 extends NewDay(2023, 22) {

  part(1) {
    test {
      """1,0,1~1,2,1
        |0,0,2~2,0,2
        |0,2,3~2,2,3
        |0,0,4~0,2,4
        |2,0,5~2,2,5
        |0,1,6~2,1,6
        |1,1,8~1,1,9""".stripMargin -> 5
    }

    execute { input =>
      showSettling = true
      val blocks = input.map { line =>
        val Array(start, end) = line.split('~')
        val Array(startX, startY, startZ) = start.split(',')
        val Array(endX, endY, endZ) = end.split(',')
        (math.min(startX.toInt, endX.toInt) to math.max(startX.toInt, endX.toInt)).flatMap { x =>
          (math.min(startY.toInt, endY.toInt) to math.max(startY.toInt, endY.toInt)).flatMap { y =>
            (math.min(startZ.toInt, endZ.toInt) to math.max(startZ.toInt, endZ.toInt)).map { z => Point3(x, y, z) }
          }
        }
      }
      var blockFell = true
      var pass = 0
      val fell = mutable.Set[Int]()
      if (showSettling) { maxZ = blocks.flatMap(_.map(_.z)).max; showSide(blocks, "start") }
      while (blockFell) {
        blockFell = false
        pass += 1
        val fellBefore = fell.toSet
        fell.clear()
        blocks.zipWithIndex.foreach { case (b, i) =>
          val minZ = b.map(_.z).min
          if (minZ > 1) {
            val lowestPoints = b.filter { p => p.z == minZ }
            val unsupported = lowestPoints.forall { pt =>
              !blocks.exists(b => b.exists { pt2 => pt2.x == pt.x && pt2.y == pt.y && pt2.z == pt.z - 1 })
            }
            if (unsupported) {
              blockFell = true
              fell += i
              blocks(i) = b.map { pt => pt.copy(z = pt.z - 1) }
            }
          }
        }
        if (showSettling) showSide(blocks, s"settling pass $pass: ${fell.size} bricks fell", highlight = fellBefore -- fell)
      }
      val supportersRMap = mutable.Map[Int, Set[Int]]().withDefaultValue(Set())
      blocks.zipWithIndex.foreach { case (b, i) =>
        if (!supportersRMap.contains(i)) supportersRMap(i) = Set()
        val minZ = b.map(_.z).min
        val lowestPoints = b.filter { p => p.z == minZ }
        lowestPoints.foreach { pt =>
          blocks.zipWithIndex.foreach {
            case (b, i2) =>
              if (b.exists { pt2 => pt2.x == pt.x && pt2.y == pt.y && pt2.z == pt.z - 1 }) {
                supportersRMap(i) += i2
              }
          }
        }
      }
      blocks.indices.count { i =>
        supportersRMap.values.forall(s => !s.contains(i) || s.size >= 2)
      }
    }
  }

  part(2) {
    test {
      """1,0,1~1,2,1
        |0,0,2~2,0,2
        |0,2,3~2,2,3
        |0,0,4~0,2,4
        |2,0,5~2,2,5
        |0,1,6~2,1,6
        |1,1,8~1,1,9""".stripMargin -> 7
    }

    execute { input =>
      showSettling = false
      val blocks = input.map { line =>
        val Array(start, end) = line.split('~')
        val Array(startX, startY, startZ) = start.split(',')
        val Array(endX, endY, endZ) = end.split(',')
        (math.min(startX.toInt, endX.toInt) to math.max(startX.toInt, endX.toInt)).flatMap { x =>
          (math.min(startY.toInt, endY.toInt) to math.max(startY.toInt, endY.toInt)).flatMap { y =>
            (math.min(startZ.toInt, endZ.toInt) to math.max(startZ.toInt, endZ.toInt)).map { z => Point3(x, y, z) }
          }
        }
      }
      var blockFell = true
      var pass = 0
      val fell = mutable.Set[Int]()
      if (showSettling) { maxZ = blocks.flatMap(_.map(_.z)).max; showSide(blocks, "start") }
      while (blockFell) {
        blockFell = false
        pass += 1
        val fellBefore = fell.toSet
        fell.clear()
        blocks.zipWithIndex.foreach { case (b, i) =>
          val minZ = b.map(_.z).min
          if (minZ > 1) {
            val lowestPoints = b.filter { p => p.z == minZ }
            val unsupported = lowestPoints.forall { pt =>
              !blocks.exists(b => b.exists { pt2 => pt2.x == pt.x && pt2.y == pt.y && pt2.z == pt.z - 1 })
            }
            if (unsupported) {
              blockFell = true
              fell += i
              blocks(i) = b.map { pt => pt.copy(z = pt.z - 1) }
            }
          }
        }
        if (showSettling) showSide(blocks, s"settling pass $pass: ${fell.size} bricks fell", highlight = fellBefore -- fell)
      }
      val supportersRMap = mutable.Map[Int, Set[Int]]().withDefaultValue(Set())
      blocks.zipWithIndex.foreach { case (b, i) =>
        if (!supportersRMap.contains(i)) supportersRMap(i) = Set()
        val minZ = b.map(_.z).min
        val lowestPoints = b.filter { p => p.z == minZ }
        lowestPoints.foreach { pt =>
          blocks.zipWithIndex.foreach {
            case (b, i2) =>
              if (b.exists { pt2 => pt2.x == pt.x && pt2.y == pt.y && pt2.z == pt.z - 1 }) {
                supportersRMap(i) += i2
              }
          }
        }
      }
      maxZ = blocks.flatMap(_.map(_.z)).max
      blocks.indices.map { i =>
        val n = countFallers(i, supportersRMap)
        showSide(blocks, s"removing brick $i would drop $n others", highlight = Set(i), coloured = Some(lastFalling - i))
        n
      }.sum
    }
  }

  def countFallers(i: Int, supportersRMap: mutable.Map[Int, Set[Int]]): Int = {
    val falling = mutable.Set[Int](i)
    var moreFall = true
    while (moreFall) {
      val fallers = supportersRMap.filter { case (_, v) => v.nonEmpty && v.diff(falling).isEmpty }
      moreFall = fallers.keySet.diff(falling).nonEmpty
      falling.addAll(fallers.keys)
    }
    lastFalling = falling.toSet
    falling.size - 1
  }

  // ---- viz: front (x, z) view, with the side (y, z) view in a panel; z up, nearest brick in front ----
  private[this] var showSettling = false
  private[this] var maxZ = 0
  private[this] var lastFalling = Set.empty[Int]
  private[this] val glyphs = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"

  /**
   * `highlight` bricks are outlined; with `coloured`, only those bricks get their own
   * colour and the rest of the tower is drawn as grey blocks.
   */
  private[this] def showSide(blocks: Array[IndexedSeq[Point3]], label: String, highlight: Set[Int] = Set.empty, coloured: Option[Set[Int]] = None): Unit = {
    /** One view: `across` picks the horizontal coordinate, `toward` the depth (smaller is nearer). */
    def view(across: Point3 => Int, toward: Point3 => Int): (Array[Array[Char]], Seq[(Int, Int)]) = {
      val width = blocks.flatMap(_.map(across)).max + 1
      val cells = Array.fill(maxZ, width)(' ')
      val owner = Array.fill(maxZ, width)(-1)
      val depth = Array.fill(maxZ, width)(Int.MaxValue)
      blocks.zipWithIndex.foreach { case (b, i) => b.foreach { p =>
        val (row, col, d) = (maxZ - p.z, across(p), toward(p))
        if (row >= 0 && row < maxZ && d < depth(row)(col)) {
          depth(row)(col) = d
          owner(row)(col) = i
          cells(row)(col) = if (coloured.forall(_(i))) glyphs(i % glyphs.length) else '#'
        }
      } }
      (cells, for (r <- cells.indices; c <- cells(r).indices if owner(r)(c) >= 0 && highlight(owner(r)(c))) yield (c, r))
    }
    val (side, sideHl) = view(_.y, _.x)
    viz.panel("side (y, z)").grid(side, highlight = sideHl) // before the main grid, whose frame carries it
    val (front, frontHl) = view(_.x, _.y)
    viz.grid(front, s"front (x, z) · $label", frontHl)
  }


}

object Day22Main extends Day22
