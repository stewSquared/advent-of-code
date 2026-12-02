val input = "r" + aoc.util.input(2026, 2).head

val colors = "roygbv".filter(input.contains)

val ans1 = input.zip(input.tail).map: (c1, c2) =>
  val i = "roygbv".indexOf(c1)
  val j = "roygbv".indexOf(c2)
  val d = (j + 6 - i) % 6
  if d == 0 then 6 else d
.sum

val counts = input.groupMapReduce(x => x)(_ => 1)(_ + _)

val ans2 = colors.map(c => (counts(c) - 1) * 6).sum + 19
