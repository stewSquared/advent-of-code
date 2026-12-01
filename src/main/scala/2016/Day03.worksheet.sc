import aoc.{Point, Dir}

val input = aoc.util.input(2016, 3).toList

def valid(shape: Vector[Int]): Boolean =
  val Vector(a, b, c) = shape
  a+b > c && a+c > b && b+c > a

val grid = input.toVector.map: line =>
  line.trim.split(' ')
    .filterNot(_.isBlank)
    .map(_.toInt)
    .toVector

val ans1 = grid.count(valid)

val shapes2 = grid.transpose.flatMap: row =>
  row.sliding(3, 3)

val ans2 = shapes2.count(valid)

//
