val input = aoc.util.input(2026, 8)

val seed = input(0).stripPrefix("Seed: ")
val start = input(1).stripPrefix("Password start: ").toLong - 1
val length = input(2).stripPrefix("Password length: ").toLong
val start2 = start + 100_000_000_000_000L

val range1 = start until (start + length)
val range2 = start2 until (start2 + length)

def flip(i: Long): Long =
  val step = ((math.sqrt(8.0*i + 1) - 1) / 2).toLong
  val offset = i - (step * (step + 1)) / 2
  step * 2 - offset

def charAt(i: Long): Char =
  if i < seed.length then seed(i.toInt)
  else charAt(flip(i - seed.length))

range1.map(charAt).mkString
range2.map(charAt).mkString
