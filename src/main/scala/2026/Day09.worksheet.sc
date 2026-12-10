import aoc.`2026`.`09`.*

import aoc.{Area, Point, Dir}

val grid = aoc.util.input(2026, 9).toVector
val area = Area(grid)

val mainBoard = Map.from[Point, Tile]:
  for p <- area.pointsIterator
  yield p -> Tile.from(grid(p))

// def part1(board: Board): Board =

def next(board: Board): Board =
  val inferences = board.collect:
    case (p, Tile.Damaged) => board.infer(p).map(p -> _)
  .flatten
  board ++ inferences.toMap

val states = LazyList.iterate(mainBoard)(next)

val endState = states.zip(states.tail).collectFirst:
  case (s, t) if s == t => s
.get

endState.tileAt(Point(0, 0))
endState.tileAt(Point(0, 1))
endState.tunnel(Point(0, 1).n)
endState.tileAt(Point(3,6))



val patch = endState.findPatch(Point(0, 1))
patch foreach println

val entrances = endState.findExits(patch).toList
entrances foreach println
entrances.map(endState.tileAt)

val exits = entrances.map(endState.tunnel)
exits foreach println
exits.map(endState.tileAt)



endState.tunnel(entrances.head)

endState.tileAt(Point(3,113))
endState.tileAt(Point(16,104))

endState.tileAt(Point(10, 102))
endState.tileAt(Point(10, 102).r)
endState.tunnel(Point(10, 102).r)
endState.tileAt(Point(15,103))

area.width
area.height
endState.values.size

val ans1 = endState.cost
println(ans1)

assert(ans1 == 8027335701L)

endState.tunnel(Point(0,0))

// val start = endState.collectFirst:
//   case (p, tile) if tile.isDamaged => p
// .get

// endState.longestPathFrom(start)

// case class Patch(points: Set[Point], exits: Set[Point])

println:
  area.draw: p =>
    endState(p).toChar

// states.take(4).foreach: state =>
//   println:
//     area.draw: p =>
//       Tile.revMapping(state(p))
//   println()

mainBoard.infer(Point(0,1))
mainBoard.tileAt(Point(0,1))




//
