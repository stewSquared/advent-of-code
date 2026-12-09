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
    val adj = for
      d <- Dir.values.toList
      q = p.move(d)
      if inBounds(q)
      tile = board(q)
      // tile = tileAt(q)
      if tile.openTo(d.reverse)
    yield (tile, d)

    val (damaged, undamaged) = adj.partition:
      case (Tile.Damaged, d) => true
      case _ => false

    import util.chaining.*

    Option.when(undamaged.size == 2):
      val List((_, d1), (_, d2)) = undamaged
      Tile.traceFrom(d1, d2)
    .orElse:
      Option.when(adj.size == 2):
        val List((_, d1), (_, d2)) = adj
        Tile.traceFrom(d1, d2)
    // .tap(println)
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

  def findExits(patch: Patch): Set[Point] =
    def findExit(p: Point): Option[Point] =
      val exits = Dir.values.flatMap: d =>
        val q = p.move(d)
        val t = tileAt(q)
        Option.when(t.isTrace && t.openTo(d.reverse))(q)
      assert(exits.size == 1, "should have already been inferred")
      exits.headOption
    patch.flatMap(findExit)

  def repair(damaged: Point): List[(Board, Point, Point)] =
    ??? /// abandoned

  def connectedBy(p: Point): (Point, Point) =
    val t = tileAt(p)
    assert(t.isTrace)
    val cs = Dir.values.collect:
      case d if t.openTo(d) => p.move(d)
    val List(c1, c2) = cs.toList
    (c1, c2)

  def tunnel(exit: Point): (Point, Int) =
    assert(tileAt(exit).isTrace)
    def search(from: Point, dist: Int, visited: Set[Point]): (Point, Int) =
      println(s"tunnel search: $from")
      if tileAt(from).isDamaged then (from, dist) else
        val (p1, p2) = connectedBy(from)
        println(s"candidates: $p1 $p2")
        if visited(p1) then
          println(s"going to $p2")
          search(p2, dist+1, visited+from)
        else
          println(s"going to $p1")
          search(p1, dist+1, visited+from)
    val back =
      val (p1, p2) = connectedBy(exit)
      if tileAt(p1).isDamaged then p1 else p2
    // not expecting tunnels of dist 2
    search(exit, 1, Set(back)).tap:
      case (p, d) => assert(d != 2)
     // TODO: verify - should we start at 1?

  def longestPathFrom(start: Point) =
    import collection.mutable.{Map, PriorityQueue}
    val cost = Map(start -> 0)
    // val repair = Map.empty[Point, Tile]
    val pq = PriorityQueue.empty[Point](using Ordering.by(cost))
    var visiting = start
    val maxCost = board.values.count(!_.isObstructed) // TODO: verify not off-by-one?
    while cost(start) < maxCost do
      println(s"visiting: $visiting (${cost(visiting)})")
      val candidates = visiting.adjacent
        .filter(inBounds)
        .filterNot(tileAt(_).isObstructed)
        .filter:
          case p if tileAt(p).isTrace =>
            tileAt(p).openTo((visiting - p).toDir).tap: b =>
              println(s"open to retuning from $p: $b")
          case _ => true
        .filterNot: p =>
          if tileAt(p).isTrace then
            val (exit, dist) = tunnel(p)
            cost.contains(exit)
          else cost.contains(p)

      if candidates.isEmpty then
        // remove dead end from cost
        println(s"found dead end: $visiting")
        cost.remove(visiting)
      else
        candidates.foreach: p =>
          if tileAt(p).isTrace then
            val (exit, dist) = tunnel(p)
            cost(exit) = cost(visiting) + dist
            pq.enqueue(exit)
            // TODO: figure out tunnel shape
          else
            cost(p) = cost(visiting) + 1
            pq.enqueue(p)
            // TODO: figure out tunnel shape
        visiting = pq.dequeue()
    cost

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

  val start = area.pointsIterator
    .find(endState.tileAt(_).isDamaged)
    .get

  println(s"starting from $start ${endState.tileAt(start)}")
  val costMap = endState.longestPathFrom(start)
  costMap.toList.sortBy(_._2) foreach println

  // println:
  //   area.draw: p =>
  //     endState(p).toChar
