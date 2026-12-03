val input = "r" + aoc.util.input(2026, 2).head

def dist(waypoints: String): Int =
  val indices = waypoints.toList.map(c => "roygbv".indexOf(c.toString))
  indices.zip(indices.tail).map:
    case (i, j) => (j - i + 5) % 6 + 1
  .sum

val ans1 = dist(input)

val colors = "roygbv".filter(input.contains)
val counts = input.groupMapReduce(x => x)(_ => 1)(_ + _)

val ans2 = colors.map(c => (counts(c) - 1) * 6).sum + dist(colors)
