package `2026`.`10`

import util.chaining.*
import aoc.{Point, Area, Dir}

def parse(input: Seq[String]): List[Vector[String]] =
  Iterator.unfold(input): lines =>
    Option.when(lines.nonEmpty):
      val (grid, rest) = lines.span(_.nonEmpty)
      grid.toVector -> rest.drop(1)
  .toList

def costMap(start: Point, grid: Vector[String]): Map[Point, Int] =
  import collection.mutable.{Map, PriorityQueue}
  val area = Area(grid)

  var visiting = start
  val cost = Map(visiting -> 0)
  val pq = PriorityQueue.empty[Point](using Ordering.by(cost)).reverse
  pq.enqueue(visiting)

  while pq.nonEmpty do
    visiting = pq.dequeue()
    for
      p <- visiting.adjacent
      if area.contains(p)
      if grid(p) != '#'
      if !cost.contains(p)
    do
      cost(p) = cost(visiting) + 1
      pq.enqueue(p)

  cost.toMap

def search1(grid: Vector[String], costMaps: Vector[Map[Point, Int]]) =
  val starts = Area(grid).pointsIterator.filter(grid(_) == '@')
    .toVector.sortBy(_.x)
  costMaps.zip(starts).map(_(_)).sum

def search2(grid: Vector[String], costMaps: Vector[Map[Point, Int]]): Long =
  import collection.mutable.{Map, PriorityQueue, Set}
  val area = Area(grid)
  val starts = area.pointsIterator.filter(grid(_) == '@')
    .toVector.sortBy(_.x)
  val goals = area.pointsIterator.filter(grid(_) == 'S')
    .toVector.sortBy(_.x)

  var visiting = starts
  val cost = Map(visiting -> 0)

  def h(state: Vector[Point]): Int =
    costMaps.zip(state).map(_(_)).max

  val pq = PriorityQueue.empty[Vector[Point]](using Ordering.by(s => cost(s) + h(s))).reverse

  def move(p: Point, d: Dir): Point =
    val q = p.move(d)
    if area.contains(q) && grid(q) != '#' then q else p

  while !visiting.sameElements(goals) do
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

@main def main(): Unit =

  val grids: List[Vector[String]] = parse(aoc.util.input(2026, 10))

  val costMaps = grids.map: grid =>
    Area(grid).pointsIterator.filter(grid(_) == 'S')
      .toVector.sortBy(_.x)
      .map(costMap(_, grid))

  def ans1 = grids.zip(costMaps).map(search1(_, _)).product
  println(ans1)

  def ans2 = grids.zip(costMaps).map(search2(_, _)).product
  println(ans2)
