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

enum RoomType:
  case Blocked
  case NS, EW, NE, NW, SE, SW
  case NSE, NSW, NEW, SEW
  case NSEW

  def toChar = this match
    case Blocked => ' '
    case NS => '║'
    case EW => '═'
    case NE => '╚'
    case NW => '╝'
    case SE => '╔'
    case SW => '╗'
    case NSE => '╠'
    case NSW => '╣'
    case NEW => '╩'
    case SEW => '╦'
    case NSEW => '╬'

  def openTo: Set[Dir] =
    import aoc.Dir.*
    this match
      case Blocked => Set()
      case NS => Set(N,S)
      case EW => Set(E,W)
      case NE => Set(N,E)
      case NW => Set(N,W)
      case SE => Set(S,E)
      case SW => Set(S,W)
      case NSE => Set(N,S,E)
      case NSW => Set(N,S,W)
      case NEW => Set(N,E,W)
      case SEW => Set(S,E,W)
      case NSEW => Set(N,S,E,W)

object RoomType:
  def forDir(d: Dir) = d match
    case Dir.N => Set(NS, NE, NW, NSE, NSW, NEW, NSEW)
    case Dir.S => Set(NS, SE, SW, NSE, NSW, SEW, NSEW)
    case Dir.E => Set(NE, SE, EW, NSE, NEW, SEW, NSEW)
    case Dir.W => Set(NW, SW, EW, NSW, NEW, SEW, NSEW)

def roomType(costMap: Map[(Dir, Dir), Long]): RoomType =
  val dirs = costMap.keySet.map(_._1)
  if Dir.values.forall(dirs.contains) then
    assert(costMap.size == 12)
    RoomType.NSEW
  else if costMap.isEmpty then RoomType.Blocked
  else dirs
    .map(RoomType.forDir)
    .reduce(_ intersect _)
    .excl(RoomType.NSEW)
    .head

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
  def search(
    visited: Set[Point],
    visiting: Set[Point],
    dist: Long
  ): Map[Dir, Long] =
    if visiting.isEmpty then Map.empty else
      val costs = exits.collect:
        case (d, p) if visiting(p) => d -> dist
      val next = visiting
        .flatMap(_.adjacent)
        .diff(visited)
        .filter(area.contains)
        .filterNot(mundane(_) == '#')
      costs ++ search(visited.union(visiting), next, dist + 1)

  exits.toList.map:
    case (d, e) =>
      val costs = search(Set.empty, Set(e), 0)
      (costs - d).map:
        case (d2, dist) => ((d, d2), dist)
  .reduce(_ ++ _)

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
