import java.security.MessageDigest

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

val chars = collection.mutable.Map.empty[Int, Char]

// for
//   i <- Iterator.from(0)
//   sum = md5(input + i)
//   if sum.startsWith("00000")
//   pos = sum(5).asDigit
//   if (0 until 8).contains(pos)
//   if !chars.contains(pos)
// do chars(pos) = sum(6)

// val ans2 = chars.toList.sortBy(_._1).map(_._2).mkString

// val posChars = LazyList.from:
//   Iterator.from(0)
//     .map(i => md5(input + i))
//     .filter(_.startsWith("00000"))
//     .collect:
//       case sum if sum.startsWith("00000") =>
//         sum(5) -> sum(6)
//     .filter:
//       case (pos, char) => ('0' until '8').contains(pos)

// val ans2 = ('0' until '8').map: i =>
//   posChars.collectFirst:
//     case (pos, char) if pos == i => char
//   .get
// .mkString
