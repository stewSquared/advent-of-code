val input = aoc.util.input(2026, 7)

val instructions = Map.from[String, String]:
  input.map:
    case s"$id is $inst" => id -> inst

import aoc.Point

def between(p: Point, q: Point): Point =
  val x = (p.x + q.x) / 2
  val y = (p.y + q.y) / 2
  Point(x, y)

val memo = collection.mutable.Map

def location(key: String): Point =
  instructions(key) match
    case s"at $x,$y" => Point(x.toInt, y.toInt)
    case s"$x,$y from $other" => location(other) + Point(x.toInt, y.toInt)
    case s"between $p and $q" => between(location(p), location(q))

val ans1 = location("SHOVEL")
