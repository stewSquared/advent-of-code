import aoc.{Point, Dir}

val input = aoc.util.input(2016, 3).toVector

def validTriangle(shape: Vector[Int]): Boolean =
  val Vector(a, b, c) = shape
  a+b > c && a+c > b && b+c > a

val trips = input.toVector.map: line =>
  line.trim.split("\\s+").map(_.toInt).toVector

val ans1 = trips.count(validTriangle)

val trips2 = trips.transpose.flatMap(_.sliding(3, 3))

val ans2 = trips2.count(validTriangle)
