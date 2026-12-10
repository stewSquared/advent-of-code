// val input = aoc.util.input(2026, 10)

@main def `2026day10`(): Unit =

  val grids: List[Vector[String]] =
    util.Using.resource(io.Source.fromResource("2026/day-10.txt")): source =>
      import collection.mutable.ListBuffer
      val lines = source.getLines()
      val grids = ListBuffer.empty[Vector[String]]
      while lines.hasNext do
        val gridLines = lines.takeWhile(_.nonEmpty)
        grids += gridLines.toVector
      grids.toList

  import aoc.{Point, Area, Dir}

  def search1(start: Point, goal: Point, grid: Vector[String]): Map[Point, Int] =
    import collection.mutable.{Map, PriorityQueue}
    val area = Area(grid)

    var visiting = start
    val cost = Map(visiting -> 0)
    val pq = PriorityQueue.empty[Point](using Ordering.by(cost)).reverse

    while visiting != goal do
      for
        p <- visiting.adjacent
        if area.contains(p)
        if grid(p) != '#'
        if !cost.contains(p)
      do
        cost(p) = cost(visiting) + 1
        pq.enqueue(p)

      visiting = pq.dequeue()

    cost.toMap

  import util.chaining.*

  def ans1 = grids.map: grid =>
    val area = Area(grid)
    val starts = area.pointsIterator.filter(grid(_) == '@')
      .toVector.sortBy(_.x)
    val goals = area.pointsIterator.filter(grid(_) == 'S')
      .toVector.sortBy(_.x)

    println(s"grid $area")

    starts.zip(goals).map:
      case (start, goal) =>
        val cost = search1(start, goal, grid)
        println(s"  robot at $start: ${cost(goal)}")
        cost(goal)
    .sum.tap(s => println(s"all robots: $s")).toLong
  .tap(ss => println(ss.mkString(" * ")))
  .product

  // println(ans1)

  def search2(grid: Vector[String]): Long =
    import collection.mutable.{Map, PriorityQueue, Set}
    val area = Area(grid)
    val starts = area.pointsIterator.filter(grid(_) == '@')
      .toVector.sortBy(_.x)
    val goals = area.pointsIterator.filter(grid(_) == 'S')
      .toVector.sortBy(_.x)

    var visiting = starts
    val cost = Map(visiting -> 0)


    // val costMaps = starts.zip(goals).map(search1(_, _, grid))
    // TODO: search from goal, until queue is empty

    def h(state: Vector[Point]): Int =
      // state.zip(goals).zip(costMaps).map:
      //   case ((p, goal), cost) =>
      //     cost(goal) cost(p)
      //     costMaps(i)(goals(i)) - costMap
      state.zip(goals).map(_.dist(_)).max

    val pq = PriorityQueue.empty[Vector[Point]](using Ordering.by(s => cost(s) + h(s))).reverse

    def move(p: Point, d: Dir): Point =
      val q = p.move(d)
      if area.contains(q) && grid(q) != '#' then q else p

    while !visiting.sameElements(goals) do
      // println:
      //   val c = cost(visiting)
      //   s"$c: " + visiting.zipWithIndex.map:
      //     case (p, i) => s"${p.x}x${p.y} (${p.dist(goals(i))})"
      //   .mkString(", ")

      for
        d <- Dir.values
        robots = visiting.map(move(_, d))
        newCost = cost(visiting) + 1
        if cost.get(robots).forall(_ > newCost)
      do
        cost(robots) = newCost
        pq.enqueue(robots)
      visiting = pq.dequeue()

    cost(visiting)

  // def ans2 = grids.map(search2).product
  // println(ans2)

  // println:
  //   val toCheck = grids.head :: grids.tail.tail
  //   toCheck.map(search2).tapEach(println).product

  // println(search2(grids(0))) // 29
  // println(search2(grids(1))) // 25
  // println(search2(grids(2))) // 37
  // println(search2(grids(3))) // 83
  // println(search2(grids(4))) // 493
  //  233650560 too low
  // 1141558262 too high
