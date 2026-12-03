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

def isTree(p: Point) = area.contains(p) && (input(p) == '#')

val allSquares = for
  x <- area.xRange
  y <- area.yRange
  p = Point(x, y)
  if isTree(p)

  x2 <- area.xRange.drop(x + 1)
  y2 <- area.yRange.drop(y)
  q = Point(x2, y2)
  if isTree(q)

  width = q.x - p.x
  height = q.y - p.y
  r = Point(q.x - height, q.y + width)
  if isTree(r)

  s = Point(p.x - height, p.y + width)
  if isTree(s)
yield (p, q, r, s)

val ans2 = allSquares.size
