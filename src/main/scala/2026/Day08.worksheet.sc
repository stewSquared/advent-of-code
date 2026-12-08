import scala.collection.immutable.NumericRange

val input = aoc.util.input(2026, 8)

val s"Seed: $seed" = input(0)
val start =
  val s"Password start: $s" = input(1)
  s.toLong - 1
val length =
  val s"Password length: $l" = input(2)
  l.toLong - 1

val range1 = (start until (start + length))
val range2 = range1.map(_ + 100_000_000_000_000L)

def triBelowIndex(x: Long) =
  ((math.sqrt(8.0*x + 1.0) - 1.0) / 2.0).floor.toLong

def tri(n: Long) = (n * (n + 1L)) / 2L

def flip(n: Long): Long =
  val i = triBelowIndex(n)
  val t = tri(i)
  t + i*2 - n

def remap(n: Long): Int =
  if n < seed.length then n.toInt
  else remap(flip(n - seed.length))

def password(indices: Seq[Long]) = indices.map(remap).map(seed).mkString
val ans1 = password(range1)
val ans2 = password(range2)
