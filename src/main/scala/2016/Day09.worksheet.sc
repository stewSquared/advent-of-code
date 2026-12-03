import java.security.MessageDigest

val lines = aoc.util.input(2016, 9)

def decompress(line: String): String = line match
  case "" => ""
  case s"(${c}x${t})$rest" =>
    val chars = c.toInt
    val times = t.toInt
    val expanded = rest.take(chars) * times
    expanded + decompress(rest.drop(chars))
  case _ =>
    val prefix = line.takeWhile(_ != '(')
    prefix + decompress(line.stripPrefix(prefix))

decompress("X(8x2)(3x3)ABCY")

val ans1 = lines.map(decompress(_).size).sum

def decompressV2(line: String): Long = line match
  case "" => 0
  case s"(${c}x${t})$rest" =>
    val chars = c.toInt
    val times = t.toInt
    val expanded = decompressV2(rest.take(chars)) * times
    expanded + decompressV2(rest.drop(chars))
  case _ =>
    val prefix = line.takeWhile(_ != '(')
    prefix.length + decompressV2(line.stripPrefix(prefix))

decompressV2("X(8x2)(3x3)ABCY")

val ans2 = lines.map(decompressV2(_)).sum
