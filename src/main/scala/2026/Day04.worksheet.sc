val input = aoc.util.input(2026, 4).toVector

def numDistinct(seg: Seq[Char]) = "roygbv".count(seg.contains).max(1)

def fewest(barcode: String): Int =
  (1 to barcode.length).find: segLength =>
    val segments = barcode.grouped(segLength)
      .map(_.padTo(segLength, '?')).toVector
    segments.transpose.forall(numDistinct(_) == 1)
  .get

val ans1 = input.map(fewest).sum
val ans2 = fewest(input.mkString)
