import java.security.MessageDigest

import aoc.{Point, Dir}

val input = aoc.util.input(2016, 7).toVector

// assume square brackets always matched

def hasAbba(seg: String): Boolean =
  seg.sliding(4).exists: s =>
    s(0) != s(1) && s(0) == s(3) && s(1) == s(2)

def supportsTLS(ip: String): Boolean =
  val r = "\\[.*\\]".r
  ip.split(r.regex).exists(hasAbba) &&
  !r.findAllIn(ip).exists(hasAbba)

supportsTLS("abba[mnop]qrst")
supportsTLS("abcd[bddb]xyyx")
supportsTLS("aaaa[qwer]tyui")
supportsTLS("ioxxoj[asdfgh]zxcvbn")

val ans1 = input.count(supportsTLS)
