val input = aoc.util.input(2026, 3).toVector

import aoc.{Point, Area}

val area = Area(input)
// val area = Area(0 until 4, 0 until 4)

val subAreas = for
  left <- area.yRange.dropRight(1)
  top <- area.xRange.dropRight(1)
  if input(Point(left, top)) == '#'
  maxSize = (area.width - left).min(area.height - top)
  size <- 2 to maxSize
  right = left + size - 1
  bot = top + size - 1
yield
  Area(left = left, right = right, top = top, bot = bot)

subAreas foreach println

val ans1 = subAreas.count: a =>
  val corners = List(
    a.topLeft,
    a.topRight,
    a.botLeft,
    a.botRight,
  )
  corners.forall(p => input(p) == '#')
