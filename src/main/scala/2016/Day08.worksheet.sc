import java.security.MessageDigest

import aoc.{Point, Area, Line}

val commands = aoc.util.input(2016, 8).toVector

type Grid = Vector[Vector[Boolean]]

val displayArea = Area(0 until 50, 0 until 6)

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
    if displayArea.yRange.contains(y) then
      val row = grid(y)
      grid.updated(y, row.takeRight(n) ++ row.dropRight(n))
    else grid

  def rotateColumn(x: Int, n: Int) =
    println(s"col $x by $n")
    if displayArea.xRange.contains(x) then
      val cols = grid.transpose
      val col = cols(x)
      val newCol = col.takeRight(n) ++ col.dropRight(n)
      cols.updated(x, newCol).transpose
    else grid

val initialDisplay: Grid =
  Vector.fill(displayArea.height)(Vector.fill(displayArea.width)(false))

val displays = commands.scanLeft(initialDisplay): (grid, line) =>
  line match
    case s"rect ${w}x${h}" =>
      grid.rect(w.toInt, h.toInt)
    case s"rotate row y=$y by $n" =>
      grid.rotateRow(y.toInt, n.toInt)
    case s"rotate column x=$x by $n" =>
      grid.rotateColumn(x.toInt, n.toInt)

val endDisplay = displays.last

val ans1 = displayArea.pointsIterator.count(endDisplay(_))

def draw(g: Grid): Unit = println:
  Area(g).draw: p =>
    if g(p) then '\u2588' else '\u2591'

draw(initialDisplay.rect(3, 2))
draw(initialDisplay.rect(3, 2).rotateColumn(1, 1))
draw(initialDisplay.rect(3, 2).rotateColumn(1, 1).rotateRow(0, 4))

displays.zip(commands).foreach: (d, c) =>
  draw(d)
  println()
  println(c)
  println()

draw(endDisplay)

//
