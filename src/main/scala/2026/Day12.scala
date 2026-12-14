package `2026`.`12`

import util.chaining.*

import aoc.{Area, Dir, Point}

type Grid = Vector[String]
type Id = Char
type CostMap = Map[(Dir, Dir), Long]

case class Room(
  id: Char,
  recursive: Vector[String],
  mundane: Vector[String])

val rooms = List.from:
  Iterator.unfold(aoc.util.input(2026, 12)): input =>
    Option.when(input.nonEmpty):
      val id = input.head.stripPrefix("Room \"").head
      val (m, r, rest) = input.drop(2).span(_.nonEmpty).pipe:
        case (r, rest) => rest.drop(1).span(_.nonEmpty).pipe:
          case (m, rest) => (m, r, rest)

      Room(id, r.toVector, m.toVector) -> rest.dropWhile(_.isEmpty)

val area = Area(rooms.head.mundane)
val size = area.width
val mid = size / 2

val exits = Map(
  Dir.N -> Point(mid, area.top),
  Dir.S -> Point(mid, area.bot),
  Dir.E -> Point(area.right, mid),
  Dir.W -> Point(area.left, mid),
)

def mundaneCostMap(mundane: Grid): Map[(Dir, Dir), Long] =
  Expansion(mundane, Map(
    '#' -> Map.empty,
    '.' -> Map.from:
      for
        d1 <- Dir.values
        d2 <- Dir.values if d2 != d1
      yield (d1, d2) -> 0L
  )).costMap

case class Expansion(recursive: Grid, lower: Map[Id, CostMap]):
  case class State(pos: Point, dir: Dir)

  def costsAt(p: Point) = Option.when(area.contains(p))(lower(recursive(p)))

  def adj(state: State): List[(State, Long)] =
    for
      exit <- Dir.values.toList if exit != state.dir
      costs <- costsAt(state.pos)
      cost <- costs.get(state.dir -> exit)
    yield State(state.pos.move(exit), exit.reverse) -> (cost + 1)

  def search(start: State, goal: State): Option[Long] =
    import collection.mutable.{PriorityQueue, Map}
    val cost = Map[State, Long](start -> 0)
    // greedy is sufficient to find the best (only) path
    def dist(state: State) = state.pos.dist(goal.pos)
    val pq = PriorityQueue[State](start)(using Ordering.by(dist)).reverse
    while pq.nonEmpty && pq.head != goal do
      val visiting = pq.dequeue()
      for (nextState, dist) <- adj(visiting) do
        cost(nextState) = dist + cost(visiting)
        pq.enqueue(nextState)
    cost.get(goal).map(_ - 1)

  def costMap: CostMap = Map.from:
    Dir.values.combinations(2).toList.flatMap:
      case Array(d1, d2) =>
        val start = State(exits(d1), d1)
        val goal = State(exits(d2).move(d2), d2.reverse)
        search(start, goal).map: dist =>
          List((d1, d2) -> dist, (d2, d1) -> dist)
        .getOrElse(Nil)

@main def main(): Unit =
  def costMaps(expansions: Int): Map[Id, CostMap] =
    if expansions == 0 then Map.from:
      rooms.map: room =>
        room.id -> mundaneCostMap(room.mundane)
    else Map.from:
      val lower = costMaps(expansions - 1)
      rooms.map: room =>
        room.id -> Expansion(room.recursive, lower).costMap

  println(costMaps(9)('T')(Dir.E -> Dir.W))
