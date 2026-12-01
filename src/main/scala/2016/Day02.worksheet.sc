import aoc.{Point, Dir}

val input = aoc.util.input(2016, 2).toList

input foreach println

val lines = input.map: str =>
  str.map:
    case 'U' => Dir.N
    case 'D' => Dir.S
    case 'L' => Dir.W
    case 'R' => Dir.E
  .toList

lines.size

def move(keypad: Map[Point, Char])(start: Point, dir: Dir): Point =
  val next = start.move(dir)
  if keypad.contains(next) then next else start

def code(keypad: Map[Point, Char], lines: List[List[Dir]]): String =
  val positions = lines.map(_.foldLeft(Point.origin)(move(keypad)))
  positions.map(keypad).mkString

val keypad1 = Map[Point, Char](
  Point.origin.u.l -> '1',
  Point.origin.u   -> '2',
  Point.origin.u.r -> '3',
  Point.origin.l -> '4',
  Point.origin   -> '5',
  Point.origin.r -> '6',
  Point.origin.d.l -> '7',
  Point.origin.d   -> '8',
  Point.origin.d.r -> '9',
)

val ans1 = code(keypad1, lines)

val keypad2 = Map[Point, Char](
  Point.origin.u.u -> '1',
  Point.origin.u.l -> '2',
  Point.origin.u   -> '3',
  Point.origin.u.r -> '4',
  Point.origin.l.l -> '5',
  Point.origin.l -> '6',
  Point.origin -> '7',
  Point.origin.r -> '8',
  Point.origin.r.r -> '9',
  Point.origin.d.l -> 'A',
  Point.origin.d -> 'B',
  Point.origin.d.r -> 'C',
  Point.origin.d.d -> 'D',
)

val ans2 = code(keypad2, lines)

//
