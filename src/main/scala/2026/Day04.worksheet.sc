val input = aoc.util.input(2026, 4).toVector

input.map(_.length).sum

def numDistinct(segment: String): Int =
  // empty set should be 1
  (segment.toSet - '?').size

def fewest(barcode: String): Int =
  val d = numDistinct(barcode)
  if d == 0 then 1 else
    (d to barcode.length).find: n =>
      val padding = "?" * (n - barcode.length % n)
      val segments = (barcode + padding).sliding(n, n)
      segments.toVector.transpose.forall: col =>
        (col.toSet - '?').size <= 1
    .get

input.map(fewest).sum
fewest(input.mkString)
