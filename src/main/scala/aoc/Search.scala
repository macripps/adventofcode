package aoc

import scala.collection.mutable

object Search {

  def breadthFirst[A](root: A, transitionFunc: A => Set[A], isGoal: A => Boolean): A = {
    val seen = mutable.Set[A](root)
    val q = mutable.Queue(root)

    while (q.nonEmpty) {
      val v = q.dequeue()
      if (isGoal(v)) {
        return v
      }
      val ws = transitionFunc(v)
      ws.foreach { w =>
        if (!seen.contains(w)) {
          seen.addOne(w)
          q.addOne(w)
        }
      }
    }
    root
  }

  def AStar[A](start: A, goal: A, neighbours: A => Iterable[A], h: A => Int): List[A] = {
    def reconstructPath(cameFrom: mutable.Map[A, A], a: A): List[A] = {
      val o = mutable.Buffer[A](a)
      var current = a
      while (cameFrom.contains(current)) {
        current = cameFrom(current)
        o.prepend(current)
      }
      o.toList
    }

    val cameFrom = mutable.Map[A, A]()
    val gScore = mutable.Map[A, Int](start -> 0)
    val fScore = mutable.Map[A, Int](start -> h(start))

    val openSet = mutable.Queue[A](start)
    while (openSet.nonEmpty) {
      val current = openSet.dequeue()
      if (current == goal) {
        return reconstructPath(cameFrom, current)
      }

      val ns = neighbours(current)
      ns.foreach { neighbour =>
        val tentativeGScore = gScore.getOrElse(current, Int.MaxValue) + 1
        if (tentativeGScore < gScore.getOrElse(neighbour, Int.MaxValue)) {
          cameFrom(neighbour) = current
          gScore(neighbour) = tentativeGScore
          fScore(neighbour) = tentativeGScore + h(neighbour)
          if (!openSet.contains(neighbour)) {
            openSet.addOne(neighbour)
          }
        }
      }
    }
    List()
  }

  /**
   * A* search: the path from `start` to the first state satisfying `goal`, or an
   * empty list. The path is a cheapest one when `h` never overestimates the cost
   * still to go (it is admissible).
   *
   * Each queue entry keeps the priority it was added with, so the queue never
   * looks states up in a map while comparing them; a state that's improved is
   * queued again, and its older entries are skipped when they come out.
   */
  def AStarWorking[A](start: A, goal: A => Boolean, neighbours: A => Iterable[A], openCost: A => Int, h: A => Int): List[A] = {
    def reconstructPath(cameFrom: mutable.Map[A, A], a: A): List[A] = {
      val o = mutable.ListBuffer[A](a)
      var current = a
      while (cameFrom.contains(current)) {
        current = cameFrom(current)
        o.prepend(current)
      }
      o.toList
    }

    val cameFrom = mutable.Map[A, A]()
    val gScore = mutable.Map[A, Int](start -> 0)

    // (f, g, state), cheapest f first.
    val openQueue = mutable.PriorityQueue[(Int, Int, A)]((h(start), 0, start))(Ordering.by[(Int, Int, A), Int](_._1).reverse)
    while (openQueue.nonEmpty) {
      val (_, g, current) = openQueue.dequeue()
      if (g == gScore(current)) { // otherwise a cheaper route to it was found after this entry was queued
        if (goal(current)) {
          return reconstructPath(cameFrom, current)
        }

        neighbours(current).foreach { neighbour =>
          val tentativeGScore = g + openCost(neighbour)
          if (tentativeGScore < gScore.getOrElse(neighbour, Int.MaxValue)) {
            cameFrom(neighbour) = current
            gScore(neighbour) = tentativeGScore
            openQueue.enqueue((tentativeGScore + h(neighbour), tentativeGScore, neighbour))
          }
        }
      }
    }
    List()
  }
}
