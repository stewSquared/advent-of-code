import java.security.MessageDigest

import aoc.{Point, Dir}

val input = aoc.util.input(2016, 7).toVector

// assume square brackets always matched

def hasABBA(seg: String): Boolean =
  seg.sliding(4).exists: s =>
    s(0) != s(1) && s(0) == s(3) && s(1) == s(2)

def findBABs(seg: String): List[String] =
  seg.sliding(3).toList.filter: s =>
    s(0) != s(1) && s(0) == s(2)

def flip(aba: String): String =
  List(aba(1), aba(0), aba(1)).mkString

val r = "\\[.*?\\]".r
def supernet(ip: String) = ip.split(r.regex).toList
def hypernet(ip: String) = r.findAllIn(ip).toList

def supportsTLS(ip: String): Boolean =
  supernet(ip).exists(hasABBA) && !hypernet(ip).exists(hasABBA)

def supportsSSL(ip: String): Boolean =
  val abas = supernet(ip).flatMap(findBABs).map(flip).toSet
  val babs = hypernet(ip).flatMap(findBABs).toSet
  abas.intersect(babs).nonEmpty

val ans1 = input.count(supportsTLS)
val ans2 = input.count(supportsSSL)

supportsTLS("abba[mnop]qrst")
supportsTLS("abcd[bddb]xyyx")
supportsTLS("aaaa[qwer]tyui")
supportsTLS("ioxxoj[asdfgh]zxcvbn")
