import java.security.MessageDigest
import collection.mutable.{Map, PriorityQueue}
import aoc.{Area, Point}

// val salt = aoc.util.input(2016, 14).head
val salt = "abc"

def md5(s: String): String =
  val digest = MessageDigest.getInstance("MD5").digest(s.getBytes)
  digest.map("%02x".format(_)).mkString

val hashes = LazyList.from(0).map(i => md5(salt + i))

md5(salt + '0')

def hasTrip(s: String): Option[Char] =
  s.sliding(3).collectFirst:
    case s if s.distinct.sizeIs == 1 => s.head

def findTrip(from: Int): (Char, Int) =
  Iterator.from(from).flatMap:
    case i => hasTrip(hashes(i)).map(_ -> i)
  .next

findTrip(0)
findTrip(19)

def findQuint(char: Char, from: Int): Option[Int] =
  (from until (from + 1000)).find: i =>
    hashes(i).contains(char.toString * 5)

findQuint('e', 40)

val keyIndices =
  Iterator.unfold(0): i =>
    Option.apply:
      val (char, j) = findTrip(i)
      findQuint(char, j+1).map(_ => j) -> (j+1)
  .flatten

keyIndices.next
keyIndices.next
// val ans1 = keyIndices.drop(63).next
findQuint(22728)

// def findKey(from: Int): In





//
