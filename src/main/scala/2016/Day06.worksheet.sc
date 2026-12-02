import java.security.MessageDigest

import aoc.{Point, Dir}

val input = aoc.util.input(2016, 6).toVector

val ans1 = input.transpose.map: col =>
  val counts = col.groupMapReduce(identity)(_ => 1)(_ + _).toList
  counts.maxBy(_._2)._1
.mkString

val ans2 = input.transpose.map: col =>
  val counts = col.groupMapReduce(identity)(_ => 1)(_ + _).toList
  counts.minBy(_._2)._1
.mkString
