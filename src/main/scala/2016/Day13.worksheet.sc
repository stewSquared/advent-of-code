import collection.mutable.{Map, PriorityQueue}
import aoc.{Area, Point}

val input = aoc.util.input(2016, 13).head.toInt
// val input = 10

val memo = Map.empty[Point, Boolean]

def isWall(p: Point) =
  lazy val calc = p match
    case Point(x, y) =>
      val n = x*x + 3*x + 2*x*y + y + y*y
      (n + input).toBinaryString.count(_ == '1') % 2 != 0
  memo.getOrElseUpdate(p, calc)

val grid = Map.empty[Point, Boolean].withDefault(isWall)

def outOfBounds(p: Point) = p.x < 0 || p.y < 0

def search(start: Point, goal: Point = Point(31,39)) =
  val cost = Map(start -> 0)
  // val pq = PriorityQueue.empty[Point](using Ordering.by(p => cost(p) + p.dist(goal))).reverse
  val pq = PriorityQueue.empty[Point](using Ordering.by(p => cost(p))).reverse
  var visiting = start
  while visiting != goal do
    visiting.adjacent
      .filterNot(isWall)
      .filterNot(outOfBounds)
      .filterNot(cost.contains).foreach: p =>
        cost(p) = cost(visiting) + 1
        pq.enqueue(p)
    visiting = pq.dequeue()
  cost.toMap

// search(Point(1, 1), Point(7,4))
val start = Point(1,1)
val goal = Point(31,39)

val cost = search(Point(1, 1))

val ans1 = cost(goal)
val ans2 = cost.count: // A* breaks this
  case (p, c) => c <= 50

//117 too low

cost(goal.r)
cost(start)
cost(start.d)

println:
  Area.bounding(cost.keySet).draw: p =>
    if isWall(p) then '\u2588'
    else if p == goal then 'G'
    else if p == start then 'S'
    // else if cost.contains(p) then '.'
    else if cost.contains(p) then cost(p).toString.last
    else ' '


//
