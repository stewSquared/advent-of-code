import util.chaining.*

import aoc.{Area, Point, Dir, Junction => RoomType}

import `2026`.`12`.*

// case class Room(
//   id: String,
//   recursive: Map[Point, String],
//   mundane: Map[Point, String])

def costMap(mundane: Grid): Map[(Dir, Dir), Long] =
  def search(
    visited: Set[Point],
    visiting: Set[Point],
    dist: Long
  ): Map[Dir, Long] =
    if visiting.isEmpty then Map.empty else
      val costs = doors.collect:
        case (d, p) if visiting(p) => d -> dist
      val next = visiting
        .flatMap(_.adjacent)
        .diff(visited)
        .filter(area.contains)
        .filterNot(mundane(_) == '#')
      costs ++ search(visited.union(visiting), next, dist + 1)

  doors.toList.map:
    case (d, e) =>
      val costs = search(Set.empty, Set(e), 0)
      (costs - d).map:
        case (d2, dist) => ((d, d2), dist)
  .reduce(_ ++ _)

val costMaps = Map.from[Char, Map[(Dir, Dir), Long]]:
  rooms.map: room =>
    room.id -> costMap(room.mundane)

val roomTypes = Map.from[Char, RoomType]:
  rooms.map: room =>
    room.id -> RoomType.from(costMaps(room.id).keySet.map(_._1))

def flood(rec: Map[Point, RoomType], edge: Set[Point]): Set[Point] =
  def adj(p: Point): Set[Point] =
    p.adjacent.filter: q =>
      rec.contains(q) && rec(q).openTo(q.dirTo(p))
  def search(visited: Set[Point], visiting: Set[Point]): Set[Point] =
    if visiting.isEmpty then visited else
      val next = visiting.flatMap(adj).diff(visited)
      search(visited ++ visiting, next)
  search(Set.empty, edge)

// point in rec to mundane room type
val recMaps: List[Map[Point, RoomType]] =
  rooms.map: room =>
    Map.from:
      area.pointsIterator.map: p =>
        val mundaneId = room.recursive(p)
        p -> roomTypes(mundaneId)

def topEdge(recMap: Map[Point, RoomType]): Set[Point] =
  recMap.keySet.filter: p =>
    p.y == area.top && recMap(p).openTo(Dir.N)

def botEdge(recMap: Map[Point, RoomType]): Set[Point] =
  recMap.keySet.filter: p =>
    p.y == area.bot && recMap(p).openTo(Dir.S)

def rightEdge(recMap: Map[Point, RoomType]): Set[Point] =
  recMap.keySet.filter: p =>
    p.x == area.right && recMap(p).openTo(Dir.E)

def leftEdge(recMap: Map[Point, RoomType]): Set[Point] =
  recMap.keySet.filter: p =>
    p.x == area.left && recMap(p).openTo(Dir.W)

def connections(recMap: Map[Point, RoomType]): List[(Dir, Dir)] =
  val top = flood(recMap, topEdge(recMap)) -> Dir.N
  val bot = flood(recMap, botEdge(recMap)) -> Dir.S
  val right = flood(recMap, rightEdge(recMap)) -> Dir.E
  val left = flood(recMap, leftEdge(recMap)) -> Dir.W
  List(top, bot, left, right).combinations(2).toList.flatMap:
    case List((a, d1), (b, d2)) => Option.when(a.intersect(b).nonEmpty):
      (d1, d2)
    case _ => ???

def isBlocked(recMap: Map[Point, RoomType]) = connections(recMap).sizeIs == 0

rooms.size

rooms.foreach: room =>
  println(s"Mundane Room ${room.id} is ${roomTypes(room.id).toChar}")
  costMaps(room.id) foreach println
  println:
    area.drawWide: p =>
      if room.mundane(p) == '#' then '\u2588' else ' '

rooms.size

recMaps.count(isBlocked)

recMaps.map(connections) foreach println

rooms.zip(recMaps).foreach:
  (room, recMap) =>
    println(s"Room: ${room.id}")
    val conn = connections(recMap)
    val liveZone =
      val directions = conn.flatMap:
        case (a, b) => List(a, b)
      .distinct
      directions.map:
        case Dir.E => flood(recMap, rightEdge(recMap))
        case Dir.S => flood(recMap, botEdge(recMap))
        case Dir.W => flood(recMap, leftEdge(recMap))
        case Dir.N => flood(recMap, topEdge(recMap))
      .foldLeft(Set.empty[Point])(_.union(_))

    println:
      area.draw: p =>
        if liveZone(p) then recMap(p).toChar else ' '
    println()


// costMap(rooms(0).mundane).toList
//   .map(_.toString)
//   .sorted
//   .foreach(println)


// ((E,N),26)
// ((E,S),26)
// ((E,W),34)

// ((N,E),26)
// ((N,S),26)
// ((N,W),34)

// ((S,E),26)
// ((S,N),26)
// ((S,W),34)

// ((W,E),34)
// ((W,N),34)
// ((W,S),34)

  // .sortBy:
  //   case ((Point(x1, y1), Point(x2, y2)), d) => (x1, y1, x2, y2)


// ((Point(0,9),Point(9,0)),26) /
// ((Point(0,9),Point(9,18)),26) \
// ((Point(0,9),Point(18,9)),34) -- E

// ((Point(9,0),Point(0,9)),26) /
// ((Point(9,0),Point(9,18)),26) |
// ((Point(9,0),Point(18,9)),34) \ E

// ((Point(9,18),Point(0,9)),26) \
// ((Point(9,18),Point(9,0)),26) |
// ((Point(9,18),Point(18,9)),34) /E

// ((Point(18,9),Point(0,9)),34)
// ((Point(18,9),Point(9,0)),34)
// ((Point(18,9),Point(9,18)),34)

// costMap(rooms(1).mundane).toList
//   .sortBy:
//     case ((Point(x1, y1), Point(x2, y2)), d) => (x1, y1, x2, y2)
//   .foreach(println)

// North is blocked off
// ((Point(0,9),Point(9,18)),34)
// ((Point(0,9),Point(18,9)),30)

// ((Point(9,18),Point(0,9)),34)
// ((Point(9,18),Point(18,9)),30)

// ((Point(18,9),Point(0,9)),30)
// ((Point(18,9),Point(9,18)),30)


// costMap(rooms(2).mundane).toList
//   .sortBy:
//     case ((Point(x1, y1), Point(x2, y2)), d) => (x1, y1, x2, y2)
//   .foreach(println)

// north blocked off
// east blocked off
// ((Point(9,18),Point(18,9)),34)
// ((Point(18,9),Point(9,18)),34)

// mundane room has four points
// want min cost from each point to the others

// recursive many entry points,
// edge entry points of all the edge rooms


//
