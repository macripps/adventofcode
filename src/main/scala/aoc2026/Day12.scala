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
      workshop('T')(L -> R)
    }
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