val ids = aoc.util.input(2026, 1).map(_.toInt)

val counts = ids.groupMapReduce(identity)(_ => 1)(_ + _)

val sorted = counts.toVector.sortBy(_._2).map(_._1)

val ans1 = sorted.takeRight(3).product

val ans2 = sorted.take(3).product
//
