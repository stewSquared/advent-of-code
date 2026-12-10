// val input = aoc.util.input(2026, 10)

2

val grids: List[Vector[String]] =
  util.Using.resource(io.Source.fromResource("2026/day-10.txt")): source =>
    import collection.mutable.ListBuffer
    val lines = source.getLines()
    val grids = ListBuffer.empty[Vector[String]]
    while lines.hasNext do
      val gridLines = lines.takeWhile(_.nonEmpty)
      grids += gridLines.toVector
    grids.toList

import aoc.{Point, Area}

grids.map(Area(_)) foreach println
grids.map(Area(_).size) foreach println

def search1(grid: Vector[String]): Int =
  import collection.mutable.{Map, PriorityQueue}
  val area = Area(grid)
  val start = area.pointsIterator.find(grid(_) == '@').get
  val roboCount = area.pointsIterator.count(grid(_) == '@')
  val goals = area.pointsIterator.filter(grid(_) == 'S').toSet

  var visiting = start
  val cost = Map(visiting -> 0)
  val pq = PriorityQueue.empty[Point](using Ordering.by(cost)).reverse

  while !goals.contains(visiting) do
    for
      p <- visiting.adjacent
      if area.contains(p)
      if grid(p) != '#'
      if !cost.contains(p)
    do
      cost(p) = cost(visiting) + 1
      pq.enqueue(p)

    visiting = pq.dequeue()

  println(cost(visiting))
  println(roboCount)
  cost(visiting) * roboCount

// val ans1 = grids.map(search1).sum

def search(grid: Vector[String]): Int =
  import collection.mutable.{Map, PriorityQueue, Set}
  val area = Area(grid)
  val robotStarts = area.pointsIterator.filter(grid(_) == '@').toVector
  val goals = area.pointsIterator.filter(grid(_) == 'S').toSet

  var visiting = robotStarts
  val visited = Vector.fill(robotStarts.size)(Set.empty[Point])
  val cost = Map(visiting -> 0)
  // val goalSum = goals.fold(_ + _)
  // def h(state: Vector[Point]): Int =
  //   state.fold(_ + _).distTo(goalSum)
  val pq = PriorityQueue.empty[Vector[Point]](using Ordering.by(cost)).reverse

  while !visiting.sameElements(goals) do
    for
      i <- visiting.indices
      r = visiting(i)
      p <- r.adjacent
      if area.contains(p)
      // TODO: cost contains
      if !visited(i).contains(p)
      if !goals.contains(p)
      if !visiting.contains(p)
      if grid(p) != '#'
    do
      val robots = visiting.updated(i, p)
      visited(i) += p
      cost(robots) = cost(visiting) + 1
      pq.enqueue(robots)
    visiting = pq.dequeue()

  cost(visiting)

search(grids(0))



  // val cost = Map.empty


//
