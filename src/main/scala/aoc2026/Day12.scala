package aoc2026

import aoc.NewDay

// Thanks Claude
class Day12 extends NewDay(2026, 12) {
  import Day12._

  part(1) {
    test(Example -> 19472200L)
    execute { in =>
      val rooms = parse(in)
      val workshop = summarise(rooms, levels = 9)
      if (viz ne aoc.Viz.Off) showZoom(rooms, 9)
      workshop('T')(L -> R)
    }
  }

  /**
   * Zooms into the workshop along the shortest path, a level at a time. Each
   * level's picture is a block's sub-blocks, each drawn as its own grid one level
   * further down, coloured by what kind of pipe piece it is, with the path through
   * them highlighted. The camera flies into one sub-block on the path; the next
   * level's picture is that same sub-block, drawn a level deeper, so the zoom
   * carries on until it reaches the walls of a single room.
   */
  private[this] def showZoom(rooms: Map[Char, Room], levels: Int): Unit = {
    val all = summaries(rooms, levels)
    val m = rooms.head._2.recursive.length
    val r = rooms.head._2.mundane.length
    val top = all(levels)('T')(L -> R)
    def width(k: Int) = BigInt(r) * BigInt(m).pow(k)

    var (name, k, from, to) = ('T', levels, L: Door, R: Door)
    while (k >= 1) {
      val here = route(rooms(name), all(k - 1), from, to)
      val (cells, path) = picture(rooms, all, name, k, here)
      val size = if (k == 1) m * r else m * m
      val steps = all(k)(name)(from -> to)
      val label = f"level $k: room $name, $from to $to, $steps%,d steps"
      viz.panel("levels").table(
        (levels to 1 by -1).map { j =>
          val d = all(j)('T')(L -> R)
          s"T at level $j" -> f"$d%,d steps, ×${d.toDouble / width(j).toDouble}%.2f its width"
        } ++ Seq(
          "now showing" -> s"room $name at level $k",
          "doors" -> s"$from → $to",
          "steps through it" -> f"$steps%,d",
          "sub-blocks on its path" -> here.size,
        ),
        highlight = Seq(s"T at level $k"),
      )
      viz.focus(0, 0, size - 1, size - 1, cut = true)
      viz.layers(cells, label, path)
      viz.mark(s"level $k")

      // Fly into the sub-block halfway along the path; its own picture comes next.
      val (y, x, a, b) = here(here.size / 2)
      val (cy, cx, cs) = if (k == 1) (y * r, x * r, r) else (y * m, x * m, m)
      viz.focus(cx, cy, cx + cs - 1, cy + cs - 1)
      viz.layers(cells, s"$label: into ${rooms(name).recursive(y)(x)} at row $y, column $x", path)
      name = rooms(name).recursive(y)(x)
      k -= 1
      from = a
      to = b
    }
    viz.flush()
    info(f"viz: zoomed from T's $top%,d steps down to a single room")
  }
}

object Day12 {
  sealed trait Door
  case object U extends Door
  case object D extends Door
  case object L extends Door
  case object R extends Door
  val Doors = Seq(U, D, L, R)

  /** One room type: its recursive grid of room names, and its mundane grid of walls. */
  case class Room(recursive: Array[String], mundane: Array[String])

  /** Steps between two of a block's middle doors, for the pairs that connect at all. */
  type Summary = Map[(Door, Door), Long]

  def parse(in: Array[String]): Map[Char, Room] = {
    val groups = in.foldLeft(List(List.empty[String])) {
      case (current :: done, "") => Nil :: current :: done
      case (current :: done, line) => (line :: current) :: done
    }.map(_.reverse).reverse.filter(_.nonEmpty)

    groups.grouped(3).map {
      case List(s"""Room "$name":""") :: recursive :: mundane :: Nil =>
        name.head -> Room(recursive.toArray, mundane.toArray)
    }.toMap
  }

  /** Every level's summaries, 0 (mundane rooms) to `levels`, for the viz. */
  def summaries(rooms: Map[Char, Room], levels: Int): IndexedSeq[Map[Char, Summary]] =
    (1 to levels).scanLeft(rooms.map { case (name, room) => name -> mundane(room) }) { (below, _) =>
      rooms.map { case (name, room) => name -> block(room, below) }
    }

  /** What kind of pipe piece a summary describes, from which of its doors connect. */
  def kind(s: Summary): String = s.size / 2 match {
    case 0 => "dead end"
    case 1 => if (s.contains(U -> D) || s.contains(L -> R)) "straight" else "turn"
    case 3 => "junction"
    case _ => "crossroads"
  }
  val Kinds = Seq("dead end", "straight", "turn", "junction", "crossroads")

  /**
   * The sub-blocks a shortest path from door `from` to door `to` passes through,
   * in order: (y, x, the door it enters by, the door it leaves by).
   */
  def route(room: Room, inner: Map[Char, Summary], from: Door, to: Door): Seq[(Int, Int, Door, Door)] = {
    val grid = room.recursive
    val m = grid.length
    def own(door: Door): (Int, Int, Door) = { val (y, x) = doorAt(door, m); (y, x, door) }
    val dist = scala.collection.mutable.Map(own(from) -> 0L)
    val prev = scala.collection.mutable.Map[(Int, Int, Door), (Int, Int, Door)]()
    val queue = scala.collection.mutable.PriorityQueue((0L, own(from)))(Ordering.by[(Long, (Int, Int, Door)), Long](-_._1))
    while (queue.nonEmpty) {
      val (d, node @ (y, x, door)) = queue.dequeue()
      if (d == dist(node)) {
        val through = inner(grid(y)(x)).collect { case ((a, b), w) if a == door => (y, x, b) -> w }
        val (dy, dx) = step(door)
        val across = if (y + dy >= 0 && y + dy < m && x + dx >= 0 && x + dx < m) Seq((y + dy, x + dx, opposite(door)) -> 1L) else Nil
        (through ++ across).foreach { case (next, w) =>
          if (d + w < dist.getOrElse(next, Long.MaxValue)) {
            dist(next) = d + w
            prev(next) = node
            queue.enqueue((d + w, next))
          }
        }
      }
    }
    val path = Iterator.iterate(own(to))(prev).takeWhile(_ != own(from)).toList.reverse
    (own(from) :: path).sliding(2).collect { case List((y, x, a), (y2, x2, b)) if y == y2 && x == x2 => (y, x, a, b) }.toSeq
  }

  /** The open cells of a shortest walk across a mundane room from door `from` to door `to`. */
  def walk(room: Room, from: Door, to: Door): Seq[(Int, Int)] = {
    val grid = room.mundane
    val n = grid.length
    val dist = bfs(grid, doorAt(from, n))
    Iterator.iterate(doorAt(to, n)) { case (y, x) =>
      Seq((-1, 0), (1, 0), (0, -1), (0, 1)).map { case (dy, dx) => (y + dy, x + dx) }.find(p => dist.get(p).contains(dist((y, x)) - 1)).get
    }.takeWhile(_ != doorAt(from, n)).toSeq :+ doorAt(from, n)
  }

  /**
   * A level-k block's picture for the viz: its sub-blocks, each drawn one level
   * further down (as pipe pieces, or as walls at level 1), and the path through
   * them, as (x, y) points.
   */
  def picture(rooms: Map[Char, Room], all: IndexedSeq[Map[Char, Summary]], name: Char, k: Int, here: Seq[(Int, Int, Door, Door)]): (Seq[(String, Seq[(Int, Int)])], Seq[(Int, Int)]) = {
    val grid = rooms(name).recursive
    val m = grid.length
    val sub = for (y <- 0 until m; x <- 0 until m) yield (y, x, rooms(grid(y)(x)))
    if (k == 1) {
      val r = rooms(name).mundane.length
      val cells = for ((y, x, room) <- sub; yy <- 0 until r; xx <- 0 until r) yield (room.mundane(yy)(xx), (x * r + xx, y * r + yy))
      val path = here.flatMap { case (y, x, a, b) => walk(rooms(grid(y)(x)), a, b).map { case (yy, xx) => (x * r + xx, y * r + yy) } }
      (Seq("wall" -> cells.collect { case ('#', p) => p }, "open" -> cells.collect { case ('.', p) => p }), path)
    } else {
      val cells = for ((y, x, room) <- sub; yy <- 0 until m; xx <- 0 until m) yield (kind(all(k - 2)(room.recursive(yy)(xx))), (x * m + xx, y * m + yy))
      val path = here.flatMap { case (y, x, a, b) =>
        route(rooms(grid(y)(x)), all(k - 2), a, b).map { case (yy, xx, _, _) => (x * m + xx, y * m + yy) }
      }
      (Kinds.map(kd => kd -> cells.collect { case (`kd`, p) => p }), path)
    }
  }

  def summarise(rooms: Map[Char, Room], levels: Int): Map[Char, Summary] = {
    var level = rooms.map { case (name, room) => name -> mundane(room) }
    (1 to levels).foreach { _ =>
      val below = level
      level = rooms.map { case (name, room) => name -> block(room, below) }
    }
    level
  }

  /** Where each door sits in an n×n grid: the middle cell of that edge. */
  def doorAt(door: Door, n: Int): (Int, Int) = door match {
    case U => (0, n / 2)
    case D => (n - 1, n / 2)
    case L => (n / 2, 0)
    case R => (n / 2, n - 1)
  }

  def mundane(room: Room): Summary = {
    val grid = room.mundane
    val n = grid.length
    Doors.flatMap { from =>
      val dist = bfs(grid, doorAt(from, n))
      Doors.filter(_ != from).flatMap { to =>
        dist.get(doorAt(to, n)).map(d => (from, to) -> d.toLong)
      }
    }.toMap
  }

  /** Steps from `start` to every open cell reachable from it. */
  def bfs(grid: Array[String], start: (Int, Int)): Map[(Int, Int), Int] = {
    val n = grid.length
    val dist = scala.collection.mutable.Map(start -> 0)
    val queue = scala.collection.mutable.Queue(start)
    while (queue.nonEmpty) {
      val (y, x) = queue.dequeue()
      for ((dy, dx) <- Seq((-1, 0), (1, 0), (0, -1), (0, 1))) {
        val (ny, nx) = (y + dy, x + dx)
        if (ny >= 0 && ny < n && nx >= 0 && nx < n && grid(ny)(nx) == '.' && !dist.contains((ny, nx))) {
          dist((ny, nx)) = dist((y, x)) + 1
          queue.enqueue((ny, nx))
        }
      }
    }
    dist.toMap
  }

  def block(room: Room, inner: Map[Char, Summary]): Summary = {
    val grid = room.recursive
    val m = grid.length
    def own(door: Door): (Int, Int, Door) = { val (y, x) = doorAt(door, m); (y, x, door) }

    def neighbours(node: (Int, Int, Door)): Iterator[((Int, Int, Door), Long)] = {
      val (y, x, door) = node
      val through = inner(grid(y)(x)).iterator.collect {
        case ((a, b), d) if a == door => (y, x, b) -> d
      }
      val (dy, dx) = step(door)
      val (ny, nx) = (y + dy, x + dx)
      val across =
        if (ny >= 0 && ny < m && nx >= 0 && nx < m) Iterator((ny, nx, opposite(door)) -> 1L)
        else Iterator.empty
      through ++ across
    }

    Doors.flatMap { from =>
      val dist = dijkstra(own(from), neighbours)
      Doors.filter(_ != from).flatMap { to =>
        dist.get(own(to)).map(d => (from, to) -> d)
      }
    }.toMap
  }

  def step(door: Door): (Int, Int) = door match {
    case U => (-1, 0)
    case D => (1, 0)
    case L => (0, -1)
    case R => (0, 1)
  }

  def opposite(door: Door): Door = door match {
    case U => D
    case D => U
    case L => R
    case R => L
  }

  def dijkstra[N](start: N, neighbours: N => Iterator[(N, Long)]): Map[N, Long] = {
    val dist = scala.collection.mutable.Map(start -> 0L)
    val queue = scala.collection.mutable.PriorityQueue((0L, start))(Ordering.by[(Long, N), Long](-_._1))
    while (queue.nonEmpty) {
      val (d, node) = queue.dequeue()
      if (d == dist(node)) {
        neighbours(node).foreach { case (next, w) =>
          if (d + w < dist.getOrElse(next, Long.MaxValue)) {
            dist(next) = d + w
            queue.enqueue((d + w, next))
          }
        }
      }
    }
    dist.toMap
  }

  val Example = """Room "T":
                  |
                  |92tt9
                  |2929t
                  |TTt2T
                  |ttt29
                  |99t9t
                  |
                  |##.##
                  |##..#
                  |..#..
                  |#...#
                  |##.##
                  |
                  |
                  |Room "t":
                  |
                  |t9tt9
                  |9t2tt
                  |t9t9t
                  |tt22t
                  |9tt29
                  |
                  |##.##
                  |##..#
                  |..#..
                  |#..##
                  |##.##
                  |
                  |
                  |Room "9":
                  |
                  |92229
                  |ttt9t
                  |t2ttt
                  |t9t29
                  |9tt9t
                  |
                  |##.##
                  |###.#
                  |..#..
                  |#.###
                  |##.##
                  |
                  |
                  |Room "2":
                  |
                  |92299
                  |222t2
                  |222t2
                  |9t222
                  |29229
                  |
                  |##.##
                  |#..##
                  |..#..
                  |##..#
                  |##.##""".stripMargin   // paste the example schematic here
}

object Day12Main extends Day12