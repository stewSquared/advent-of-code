import aoc.{Area, Point, Dir}

val grid = aoc.util.input(2026, 9).toVector

enum Tile(val cost: Int):
  case Obstruction extends Tile(0)
  case Damaged extends Tile(0)
  case NS extends Tile(2)
  case EW extends Tile(3)
  case SE extends Tile(5)
  case SW extends Tile(7)
  case NE extends Tile(11)
  case NW extends Tile(13)

  def openTo(d: Dir) = (d, this) match
    case (Dir.N, Damaged|NS|NE|NW) => true
    case (Dir.S, Damaged|NS|SE|SW) => true
    case (Dir.E, Damaged|EW|NE|SE) => true
    case (Dir.W, Damaged|EW|NW|SW) => true
    case _ => false

  def undamaged = this match
    case Obstruction => false
    case Damaged => false
    case NS => true
    case EW => true
    case SE => true
    case SW => true
    case NE => true
    case NW => true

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

val area = Area(grid)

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

    Option.when(undamaged.size == 2):
      val List((_, d1), (_, d2)) = undamaged
      Tile.traceFrom(d1, d2)
    .orElse:
      Option.when(adj.size == 2):
        val List((_, d1), (_, d2)) = adj
        Tile.traceFrom(d1, d2)
  end infer

  def positionFactor(p: Point): Long =
    1L + p.y + p.x*1000L

  def cost: Long = board.map:
    case (pos, tile) => positionFactor(pos) * tile.cost
  .sum


type Board = Map[Point, Tile]

val mainBoard = Map.from[Point, Tile]:
  for p <- area.pointsIterator
  yield p -> Tile.from(grid(p))

def next(board: Board): Board =
  val inferences = board.collect:
    case (p, Tile.Damaged) => board.infer(p).map(p -> _)
  .flatten
  board ++ inferences.toMap

val states = LazyList.iterate(mainBoard)(next)

val endState = states.zip(states.tail).collectFirst:
  case (s, t) if s == t => s
.get

endState.values.size

println:
  area.draw: p =>
    endState(p).toChar

val ans1 = endState.cost

// states.take(4).foreach: state =>
//   println:
//     area.draw: p =>
//       Tile.revMapping(state(p))
//   println()

mainBoard.infer(Point(0,1))
mainBoard.tileAt(Point(0,1))




//
