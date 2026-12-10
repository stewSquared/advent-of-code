import aoc.`2026`.`09`.*

import aoc.{Area, Point, Dir}

val grid = aoc.util.input(2026, 9).toVector
val area = Area(grid)

val mainBoard = Map.from[Point, Tile]:
  for p <- area.pointsIterator
  yield p -> Tile.from(grid(p))

def next(board: Board): Board =
  val inferences = board.collect:
    case (p, Tile.Damaged) => board.infer(p).map(p -> _)
  .flatten
  board ++ inferences.toMap

val states = LazyList.iterate(mainBoard)(next)

val partialFix = states.zip(states.tail).collectFirst:
  case (s, t) if s == t => s
.get

val ans1 = partialFix.cost

println:
  area.copy(xRange = area.xRange.take(40)).draw: p =>
    partialFix.tileAt(p).toChar

val patch = partialFix.findPatch(Point(58,122))

patch foreach println
Area.bounding(patch)

println:
  Area.bounding(patch).draw: p =>
    partialFix.tileAt(p).toChar

// ╗║║╚░░░
// ╚╝░░░░░
// ░░░░░░╔
// ░░╚╝░░║
// ╚░░░░░║
//

val exits = partialFix.findExits(patch).toMap

exits.foreach: e =>
  println(e -> partialFix.tunnel(e))

val repair = partialFix.repairPatch(patch)

println:
  Area.bounding(patch).draw: p =>
    repair.tileAt(p).toChar

// ╗║║╚╗║╔
// ╚╝║╔╝║╚
// ═╗║║╔╝╔
// ╔╝╚╝╚╗║
// ╚═╗╔╗║║
//

val repaired = partialFix.repairFull
val ans2 = repaired.cost

println:
  area.copy(area.xRange.take(40)).draw: p =>
    repaired.tileAt(p).toChar
