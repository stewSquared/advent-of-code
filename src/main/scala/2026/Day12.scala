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

@main def main(): Unit =
  val mundaneCostMaps = Map.from[Id, CostMap]:
    rooms.map: room =>
      room.id -> mundaneCostMap(room.mundane)

  def costMaps(expansions: Int): Map[Id, CostMap] =
    if expansions == 0 then mundaneCostMaps else
      val lower = costMaps(expansions - 1)

      def costMap(recursive: Grid): CostMap =
        def search(start: (Dir, Point), goal: (Dir, Point)): Option[Long] =
          // println(s">>> searching $start to $goal")
          import collection.mutable.{PriorityQueue, Map}
          val minCost = Map[(Dir, Point), Long](start -> 0)
          val pq = PriorityQueue[(Dir, Point)](start)(using Ordering.by(minCost)).reverse
          var visiting = start // not used

          while pq.headOption.forall(_ != goal) && pq.nonEmpty do
            visiting = pq.dequeue()
            val id = recursive(visiting._2)
            val costs = lower(id)
            // println(s"  costs: $costs")
            Dir.values.filterNot(_ == visiting._1).flatMap: d =>
              val nextState = (d.reverse -> visiting._2.move(d))
              costs.get(visiting._1 -> d).map: cost =>
                nextState -> (cost + 1)
            .filterNot:
              case (state, dist) => minCost.contains(state)
            .filter:
              case (state@(_, p), _) =>
                area.contains(p) || state == goal
            .foreach:
              case (state, dist) =>
                minCost(state) = minCost.get(state).getOrElse(dist + minCost(visiting))
                pq.enqueue(state)
          // if minCost.contains(goal) then
          //   println(s"  $start to $goal: ${minCost(goal)}")
          // else
          //   println(s"  $start to $goal: not found, ${minCost.size} states checked")
          //   val closest = minCost.toList
          //     .minBy(_._1._2.dist(goal._2))
          //   println(s"  closest found: $closest")
          minCost.get(goal).map(_ - 1)
        end search

        Dir.values.combinations(2).toList.flatMap:
          case Array(d1, d2) =>
            // println(s"  finding $d1 to $d2")
            val start = d1 -> exits(d1)
            val goal = d2.reverse -> exits(d2).move(d2)
            search(start, goal).map: dist =>
              List((d1, d2) -> dist, (d2, d1) -> dist)
            .getOrElse(Nil)
        .toMap
      end costMap


      rooms.map: room =>
        // println(s"> calculating: ${room.id}")
        room.id -> costMap(room.recursive)
      .toMap

    end if

  println(costMaps(9)('T')(Dir.E, Dir.W))
  // 20438921

  // 930333342107659

  // costMaps(1) foreach println

  // costMaps(3).foreach:
  //   case (id, costs) =>
  //     println(s"subroom $id:")
  //     costs.foreach:
  //       case ((from, to), dist) => println(s"$from -> $to: $dist")
