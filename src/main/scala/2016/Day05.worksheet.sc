import java.security.MessageDigest

import collection.immutable.SortedMap

import aoc.{Point, Dir}

val input = aoc.util.input(2016, 5).head

val md = MessageDigest.getInstance("MD5")

def md5(str: String): String =
  java.util.HexFormat.of.formatHex(md.digest(str.getBytes))

val ans1 = Iterator.from(0)
  .map(i => md5(input + i))
  .filter(_.startsWith("00000"))
  .collect:
    case sum if sum.startsWith("00000") => sum(5)
  .take(8)
  .mkString

val ans2 = Iterator.from(0)
  .map(i => md5(input + i))
  .collect:
    case sum if sum.startsWith("00000") => sum(5).asDigit -> sum(6)
  .filter:
    case (index, char) => (0 until 8).contains(index)
  .scanLeft(SortedMap.empty[Int, Char]):
    case (acc, (i, c)) => if acc.contains(i) then acc else acc.updated(i, c)
  .find(_.keys.size == 8)
  .get.values.mkString
