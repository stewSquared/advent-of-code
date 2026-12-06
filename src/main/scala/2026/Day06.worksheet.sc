val input = aoc.util.input(2026, 6)

// val adj = Map.from[Int, List[Int]]:
//   input.map:
//     case s"$l-$ls" => l.toInt -> ls.split(',').map(_.toInt).toList

// val rev = adj.flatMap:
//   case (k, vs) => vs.map(v => v -> k)
// .groupMap(_._1)(_._2)

val adj = Map.from[Int, Set[Int]]:
  input.flatMap:
    case s"$n-$ns" =>
      val k = n.toInt
      val vs = ns.split(',').map(_.toInt)
      vs.flatMap(v => List(v -> k, k -> v))
  .groupMap(_._1)(_._2)
  .map:
    case (k, vs) => k -> vs.toSet

val ids = adj.toList.flatMap:
  case (k, vs) => vs + k
.toSet

ids.size

def maxDist(n: Int): Int =
  def search(d: Int, visiting: Set[Int], visited: Set[Int]): Int =
    // if visiting.isEmpty then Map.empty else
    val next = visiting.flatMap(adj).diff(visited)
    if next.isEmpty then d else
      search(d + 1, next, visited.union(visiting))
  search(0, Set(n), Set.empty)

// maxDist(1469)

// val ans1 = ids.minBy(maxDist)
// 1594
val center = 1594

def dist(m: Int, n: Int): Int =
  def search(d: Int, visiting: Set[Int], visited: Set[Int]): Int =
    if visiting.contains(n) then d else
      val next = visiting.flatMap(adj).diff(visited)
      search(d + 1, next, visited.union(visiting))
  search(0, Set(m), Set.empty)

adj(1594)
dist(1594, 86)
adj(86)

import aoc.{Point, Area}

def pointsAtDist(p: Point, dist: Int): Set[Point] =
  def search(d: Int, visiting: Set[Point], visited: Set[Point]): Set[Point] =
    if d == dist then visiting else
      val next = visiting.flatMap(_.adjacent).diff(visited)
      search(d + 1, next, visited.union(visiting))
  search(0, Set(p), Set.empty)

val point1 = Point(47, 30)
val point2 = Point(29, 59)
val point3 = Point(56, 35)

val dist1 = dist(1, 2026)
val dist2 = dist(2, 2026)
val dist3 = dist(3, 2026)

val points1 = pointsAtDist(point1, dist1)
val points2 = pointsAtDist(point2, dist2)
val points3 = pointsAtDist(point3, dist3)

val candidates = points1.intersect(points2).intersect(points3)
candidates.size

val twoAway = adj(2026).flatMap(adj)
twoAway.filter(dist(_, 1) == 33)
twoAway.filter(dist(_, 2) == dist2)
twoAway.filter(dist(_, 3) == dist3)

val search201: LazyList[Int] =
  def search(prev: Int, current: Int): LazyList[Int] =
    println(s"search from prev: $prev current: $current")
    val next = adj(current).flatMap(adj)
      .filter(_ != current)
      .filter(_ != prev)
      .filter(dist(_, 1) == dist1)
      .filter(dist(_, 2) == dist2)
      .filter(dist(_, 3) == dist3)
      .headOption

    println(s"next: $next")

    if next.isEmpty then current #:: LazyList.empty
    else current #:: search(prev = current, current = next.get)

  search(2026, 201)

candidates.toList.sortBy(_.x).apply(2)
candidates.toList.sortBy(-_.x).apply(2) // <- wrong!

// adj(201).flatMap(adj)
//   .filter(dist(_, 1) == dist1)
//   .filter(_ == 2026)



search201.take(4).toList

// candidates.intersect(pointsAtDist(Point(40,40), 10))

val area = Area(0 to 80, 0 to 80)

println:
  area.draw: p =>
    if points1(p) then '1'
    else if points2(p) then '2'
    else if points3(p) then '3'
    else '.'



pointsAtDist(Point(47, 30), 1)
pointsAtDist(Point(47, 30), 2).size
pointsAtDist(Point(47, 30), 3).size

dist(1, 2026)
maxDist(1594)
dist(1594, 1)
dist(1594, 2)
dist(1594, 3)
dist(1594, 2026)




// val memo = collection.mutable.Map.empty[(Int, Int), Int]

// def minDist(n: Int, m: Int): Int =
//   lazy val dist = adj(n).map(minDist(_, m)).min + 1
//   memo.getOrElseUpdate((n, m), dist)

// ids(1469)
// ids(544)
// minDist(1469, 544)

//
