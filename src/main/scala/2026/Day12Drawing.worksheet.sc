import util.chaining.*

import aoc.{Area, Point, Dir, Junction => RoomType}

import `2026`.`12`.*

val costMaps = Map.from[Char, Map[(Dir, Dir), Long]]:
  rooms.map: room =>
    room.id -> mundaneCostMap(room.mundane)

val roomTypes = Map.from[Char, RoomType]:
  rooms.map: room =>
    room.id -> RoomType.from(costMaps(room.id).keySet.map(_._1))

def flood(rec: Map[Point, RoomType], door: Point): Set[Point] =
  def adj(p: Point): Set[Point] =
    p.adjacent.filter: q =>
      area.contains(q) && rec(q).openTo(q.dirTo(p))
  def search(visited: Set[Point], visiting: Set[Point]): Set[Point] =
    if visiting.isEmpty then visited else
      val next = visiting.flatMap(adj).diff(visited)
      search(visited ++ visiting, next)
  search(Set.empty, Set(door))

// point in rec to mundane room type
val recMaps: List[Map[Point, RoomType]] =
  rooms.map: room =>
    Map.from:
      area.pointsIterator.map: p =>
        val mundaneId = room.recursive(p)
        p -> roomTypes(mundaneId)

def connections(recMap: Map[Point, RoomType]): List[(Dir, Dir)] =
  val top = flood(recMap, doors(Dir.N)) -> Dir.N
  val bot = flood(recMap, doors(Dir.S)) -> Dir.S
  val right = flood(recMap, doors(Dir.E)) -> Dir.E
  val left = flood(recMap, doors(Dir.W)) -> Dir.W
  List(top, bot, left, right).combinations(2).toList.flatMap:
    case List((a, d1), (b, d2)) => Option.when(a.intersect(b).nonEmpty):
      (d1, d2)
    case _ => ???

rooms.foreach: room =>
  println(s"Mundane Room ${room.id} is ${roomTypes(room.id).toChar}")
  costMaps(room.id) foreach println

  val liveZone =
    val rt =
      Map.empty[Point, RoomType].withDefault: p =>
        if room.mundane(p) == '#' then RoomType.Blocked else RoomType.NSEW

    connections(rt).flatMap:
      case (a, b) => List(a, b)
    .distinct
    .map(d => flood(rt, doors(d)))
    .foldLeft(Set.empty[Point])(_.union(_))


  println:
    area.drawWide: p =>
      if room.mundane(p) == '#' then '\u2588'
      else if liveZone(p) then ' '
      else '#'


rooms.zip(recMaps).foreach:
  (room, recMap) =>
    val recCostMap = Expansion(room.recursive, costMaps).costMap
    val roomType = RoomType.from(recCostMap.keySet.map(_._1))
    println(s"Recursive Room ${room.id} is ${roomType.toChar}")
    recCostMap foreach println
    val liveZone =
      connections(recMap).flatMap:
        case (a, b) => List(a, b)
      .distinct
      .map(d => flood(recMap, (doors(d))))
        .foldLeft(Set.empty[Point])(_.union(_))

    println:
      area.draw: p =>
        if liveZone(p) then recMap(p).toChar else ' '
    println()
