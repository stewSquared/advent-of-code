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

endState.tileAt(Point(33,0))

val patch = endState.findPatch(Point(104,2))

patch foreach println
Area.bounding(patch)

println:
  Area.bounding(patch).draw: p =>
    endState.tileAt(p).toChar

endState.findExits(patch).toMap foreach println

import Dir.*
// (Point(32,0),W)
endState.tunnel((Point(32,0),W))

// (Point(32,1),W)
endState.tunnel((Point(32,1),W))
// (Point(32,2),W)
endState.tunnel((Point(32,2),W))

// (Point(33,2),S)

// (Point(34,0),E)
// (Point(34,1),E)


def findPatches(board: Board, ps: List[Patch]): List[Patch] =
  area.pointsIterator
    .filter(p => !ps.exists(_.contains(p)))
    .find(board.tileAt(_).isDamaged)
    .map(board.findPatch)
    .fold(ps)(p => findPatches(board, p::ps))

val patches = findPatches(endState, Nil)

patches.size

val repairs = patches.map(endState.repair)
repairs.count(_.isDefined)

val endState2 = repairs.flatten.foldLeft(endState):
  case (board, (r, _, _)) => board ++ r


val patches2 = findPatches(endState2, Nil)

patches2.size

val repairs2 = patches2.map(endState2.repair)
repairs2.count(_.isDefined)

val endState3 = repairs2.flatten.foldLeft(endState2):
  case (board, (r, _, _)) => board ++ r

findPatches(endState3, Nil).size


// endState.repairFull

endState.repair(patch)
endState.repair(patch).size

val (repair, _ , _) = endState.repair(patch).get

repair.size

println:
  Area.bounding(patch).draw: p =>
    if repair.contains(p) then
      repair.tileAt(p).toChar
    else endState.tileAt(p).toChar

// ╗╚═╝
// ╚╗╔═
// ╔╝╚╗
// ║╔═╝
// ╝║╔╗
//

// ╗╚═╝
// ╚╗░╔
// ╔╝░║
// ║╔═╝
// ╝║╔╗
//


// ..═╝
// ..╔═
// ..╚╗
// ║╔═.
// ╝║..
//

// ..═╝
// ...╔
// ...║
// ║╔═.
// ╝║..
//

// ═╗.
// .║.
// .║

3
endState.tileAt(Point(0, 0))
endState.tileAt(Point(0, 1))
// endState.tunnel(Point(0, 1).n, Dir.S)
endState.tileAt(Point(3,6))



// val patch = endState.findPatch(Point(0, 1))
// patch foreach println

// val entrances = endState.findExits(patch).toList
// entrances foreach println
// entrances.map(endState.tileAt)

// val exits = entrances.map(endState.tunnel)
// exits foreach println
// exits.map(endState.tileAt)
// endState.tunnel(entrances.head)

endState.tileAt(Point(3,113))
endState.tileAt(Point(16,104))

// endState.tileAt(Point(10, 102))
// endState.tileAt(Point(10, 102).r)
// endState.tunnel(Point(10, 102).r)
// endState.tileAt(Point(15,103))

area.width
area.height
endState.values.size

val ans1 = endState.cost
println(ans1)

assert(ans1 == 8027335701L)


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
