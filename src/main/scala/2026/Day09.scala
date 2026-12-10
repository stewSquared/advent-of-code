package aoc.`2026`.`09`

import aoc.{Area, Point, Dir}
import util.chaining.*

val grid = aoc.util.input(2026, 9).toVector
val area = Area(grid)

enum Tile(val cost: Int):
  case Obstruction extends Tile(0)
  case Damaged extends Tile(0)
  case NS extends Tile(2)
  case EW extends Tile(3)
  case SE extends Tile(5)
  case SW extends Tile(7)
  case NE extends Tile(11)
  case NW extends Tile(13)

  def isTrace: Boolean = this match
    case NS | EW | SE | SW | NE | NW => true
    case _ => false

  def openTo(d: Dir) = (d, this) match
    case (Dir.N, Damaged|NS|NE|NW) => true
    case (Dir.S, Damaged|NS|SE|SW) => true
    case (Dir.E, Damaged|EW|NE|SE) => true
    case (Dir.W, Damaged|EW|NW|SW) => true
    case _ => false

  def isObstructed = this match
    case Obstruction => true
    case _ => false

  def isDamaged = this match
    case Damaged => true
    case _ => false

  override def toString = this.toChar.toString

  def toChar: Char = this match
    case Obstruction => '\u2588'
    case Damaged => '\u2591'
    case NS => '\u2551'
    case EW => '\u2550'
    case SE => '\u2554'
    case SW => '\u2557'
    case NE => '\u255A'
    case NW => '\u255D'

object Tile:
  val mapping = Map[Char, Tile](
    '#' -> Tile.Obstruction,
    '.' -> Tile.Damaged,
    '|' -> Tile.NS,
    '-' -> Tile.EW,
    'F' -> Tile.SE,
    '7' -> Tile.SW,
    'L' -> Tile.NE,
    'J' -> Tile.NW,
  )
  val revMapping = mapping.map(_.swap)
  def from(char: Char): Tile = mapping(char)
  def traceFrom(d1: Dir, d2: Dir): Tile =
    require(d1 != d2)
    import Dir.*
    (d1, d2) match
      case (N,S) | (S,N) => NS
      case (N,E) | (E,N) => NE
      case (N,W) | (W,N) => NW
      case (S,E) | (E,S) => SE
      case (S,W) | (W,S) => SW
      case (E,W) | (W,E) => EW
      case _ => ???

extension(board: Board)
  def inBounds(p: Point) = area.contains(p)

  def tileAt(p: Point): Tile =
    if inBounds(p) then board(p)
    else Tile.Obstruction

  def infer(p: Point): Option[Tile] =
    val openDirs = for
      d <- Dir.values.toList
      tile = tileAt(p.move(d))
      if tile.openTo(d.reverse)
    yield (d, tile)

    Option.when(openDirs.size == 2):
      val List((d1, _), (d2, _)) = openDirs
      Tile.traceFrom(d1, d2)
    .orElse:
      val traces = openDirs.filter(_._2.isTrace)
      Option.when(traces.size == 2):
        val List((d1, _), (d2, _)) = traces
        Tile.traceFrom(d1, d2)
  end infer

  def cost: Long =
    def positionFactor(p: Point) = 1L + p.y + p.x*1000L
    board.map:
      case (pos, tile) => positionFactor(pos) * tile.cost
    .sum

  def findPatch(p: Point): Patch =
    require(tileAt(p) == Tile.Damaged)
    def search(visited: Patch, current: Patch): Patch =
      if current.isEmpty then visited else
        val next = current
          .flatMap(_.adjacent)
          .diff(visited)
          .filter(tileAt(_).isDamaged)
        search(visited.union(current), next)
    search(visited = Set.empty, current = Set(p))

  def findExits(patch: Patch): List[(Point, Dir)] =
    def findExit(p: Point): List[(Point, Dir)] =
      val exits = Dir.values.flatMap: d =>
        val t = tileAt(p.move(d))
        Option.when(t.isTrace && t.openTo(d.reverse))(p -> d)
      // assert(exits.size == 1, s"should have already been inferred: findExit($p)")
      exits.toList
    patch.toList.flatMap(findExit)

  def repair(patch: Patch): Option[(Board, Point, Point)] =
    val tunnelDirs = findExits(patch).toMap

    val (loops, connections) = tunnelDirs
      .map:
        case (p, d) => p -> tunnel(p -> d)
      .partition:
        case (start, end) => patch.contains(end)

    def search(start: (Point, Dir), end: Point, blocked: Set[Point]): List[Map[Point, Tile]] =
      // println(start)
      val (p, back) = start
      require(blocked(p), s"$start should be blocked to avoid loop")
      require(patch.contains(p))
      if p == end then
        if patch.forall(blocked) then
          val trace = Tile.traceFrom(back, tunnelDirs(end))
          List(Map(p -> trace))
        else Nil.tap(_ => "reached end without blocking loops")
      else if loops.contains(p) && !blocked(loops(p)) then
        val exit = loops(p)
        assert(p != exit)
        if blocked(exit) then Nil.tap(_ => println("giving up")) else
          search(exit -> tunnelDirs(exit), end, blocked + exit).map: traces =>
            traces + (p -> Tile.traceFrom(back, tunnelDirs(p)))
      else
        for
          // TODO: reuse infer?
          forward <- Dir.values.toList.filterNot(_ == back)
          q = p.move(forward)
          if !blocked(q)
          if tileAt(q).isDamaged
          traces <- search(q -> forward.reverse, end, blocked + q)
        yield traces + (p -> Tile.traceFrom(back, forward))

    Option.when(connections.sizeIs == 2):
      val List(start, end) = connections.keys.toList
      val options = search(start -> tunnelDirs(start), end, Set(start))
      assert(options.sizeIs == 1, s"more than one solution found for patch at ${patch.head}")
      (options.head, start, end)

    // if connections.sizeIs != 2 then Nil else
    //   val List(start, end) = connections.keys.toList
    //   search(start -> tunnelDirs(start), end, Set(start)).map: r =>
    //     (r, start, end)

  def repairFull: Board =
    def findPatches(board: Board, ps: List[Patch]): List[Patch] =
      area.pointsIterator
        .filter(p => !ps.exists(_.contains(p)))
        .find(board.tileAt(_).isDamaged)
        .map(board.findPatch)
        .fold(ps)(p => findPatches(board, p::ps))

    def loop(board: Board, patches: List[Patch]): Board =
      println(s"repairing ${patches.size} patches")
      if patches.isEmpty then board else
        val repairs = patches.flatMap(board.repair)
        val newBoard = repairs.foldLeft(board):
          case (board, (r, _, _)) => board ++ r
        val patchesRemaining = patches.filter: p =>
          newBoard.tileAt(p.head).isDamaged
        if patchesRemaining.size == patches.size then newBoard
        else loop(newBoard, patchesRemaining)

    loop(board, findPatches(board, Nil))

  def connectedBy(p: Point): (Point, Point) =
    val t = tileAt(p)
    assert(t.isTrace)
    val cs = Dir.values.collect:
      case d if t.openTo(d) => p.move(d)
    val List(c1, c2) = cs.toList
    (c1, c2)

  def tunnel(start: (Point, Dir)): Point =
    def search(from: Point, visited: Set[Point]): Point =
      if tileAt(from).isDamaged then from else
        val (p1, p2) = connectedBy(from)
        if visited(p1) then
          search(p2, visited+from)
        else
          search(p1, visited+from)
    val (p, d) = start
    require(tileAt(p).isDamaged)
    require(tileAt(p.move(d)).isTrace)
    search(p.move(d), Set(p))

  // def repair: Board =
  //   val start = board.values.find(_.isDamaged).get
  //   board ++ longestPathFrom(start)

type Board = Map[Point, Tile]
type Patch = Set[Point]

@main def main(): Unit =

  val mainBoard = Map.from[Point, Tile]:
    for p <- area.pointsIterator
    yield p -> Tile.from(grid(p))

  import util.chaining.*

  def next(board: Board): Board =
    val inferences = board.iterator.collect:
      case (p, Tile.Damaged) =>
        board.infer(p).map(p -> _)
    .flatten
    board ++ inferences.toMap

  val states = LazyList.iterate(mainBoard)(next)

  val endState = states.zip(states.tail).collectFirst:
    case (s, t) if s == t => s
  .get

  val ans1 = endState.cost
  println(ans1)

  val repaired = endState.repairFull

  println:
    area.draw: p =>
      repaired.tileAt(p).toChar

  println(repaired.cost)
  // 8337627621 too low

  // println:
  //   area.draw: p =>
  //     endState(p).toChar
