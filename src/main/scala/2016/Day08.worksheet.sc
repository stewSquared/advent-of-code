import java.security.MessageDigest

import aoc.{Point, Area, Line}

val input = aoc.util.input(2016, 8).toVector

type Grid = Vector[Vector[Boolean]]

val displayArea = Area(0 until 150, 0 until 6)

// TODO: add generic to library
extension [T](grid: Grid)
  def updated(p: Point, value: Boolean): Grid =
    grid.updated(p.y, grid(p.y).updated(p.x, value))

  def rect(w: Int, h: Int): Grid =
    println(s"rect $w $h")
    val points = for
      y <- 0 until h
      x <- 0 until w
      p = Point(x, y)
      if displayArea.contains(p)
    yield p

    points.foldLeft(grid)((g, p) => g.updated(p, true))

  def rotateRow(y: Int, n: Int) =
    println(s"row $y by $n")
    val row = grid(y)
    grid.updated(y, row.takeRight(n) ++ row.dropRight(n))

  def rotateColumn(x: Int, n: Int) =
    println(s"col $x by $n")
    grid.transpose.rotateRow(x, n).transpose

val initialDisplay: Grid =
  Vector.fill(6)(Vector.fill(50)(false))


// input.foldLeft(initialDisplay): (grid, line) =>
//   line match
//     case s"rect ${w}x${h}" =>
//       grid.rect(w.toInt, h.toInt)
//     case s"rotate row y=$y by $n" =>
//       grid.rotateRow(y.toInt, n.toInt)
//     case s"rotate column x=$x by $n" =>  // TODO add guards
//       grid.rotateRow(x.toInt, n.toInt)



def draw(g: Grid): Unit = println:
  Area(g).draw: p =>
    if g(p) then '#' else '.'

draw(initialDisplay.rect(3, 2))

draw(initialDisplay.rect(3, 2).rotateColumn(1, 1))

draw(initialDisplay.rect(3, 2).rotateColumn(1, 1).rotateRow(0, 4))



//
