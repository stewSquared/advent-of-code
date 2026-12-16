import aoc.Point

val input = aoc.util.input(2026, 7)

input.size

enum Inst:
  case At(p: Point)
  case From(y: String, v: Point, x: String)
  case Between(z: String, x: String, y: String)

  def ids: Set[String] = this match
    case At(p) => Set()
    case From(y, v, x) => Set(y, x)
    case Between(z, x, y) => Set(x, y, z)

import Inst.*

def point(s: String): Point =
  val s"$x,$y" = s
  Point(x.toInt, y.toInt)

println:
  input.flatMap:
    case s"$x is at $p" =>
      List(s"$x -- \"$p\"")
    case s"$y is $v from $x" =>
      List(s"$y -- $x")
    case s"$z is between $x and $y" =>
      List(
        s"$z -- $x[style=dashed]",
        s"$z -- $y[style=dashed]"
      )
  .mkString("graph G {\n", "\n" ,"\n}")

val instructions: Map[String, List[Inst]] =
  input.flatMap:
    case s"$x is at $p" => List(x -> At(point(p)))
    case s"$y is $v from $x" =>
      val inst = From(y=y, v=point(v), x=x)
      List(y -> inst, x -> inst)
    case s"$z is between $x and $y" =>
      val inst = Between(z=z, x=x, y=y)
      List(z -> inst, y -> inst, x -> inst)
  .groupMap(_._1)(_._2)

instructions("SBD") foreach println

instructions("SBD") foreach println
instructions("HTSPVW") foreach println
instructions("BWFQQB") foreach println


// Between(SBD,QTDGF,RHF)
// From(SBD,Point(-375,-62),PP)
// Between(HTSPVW,SBD,BWFQQB)

def past(p: Point, q: Point): Point = q + (q - p)

def between(p: Point, q: Point): Point =
  val x = (p.x + q.x) / 2
  val y = (p.y + q.y) / 2
  Point(x, y)

instructions.size

val memo = collection.mutable.Map.empty[String, Point]

def location(id: String, visited: Set[String]): Option[Point] =
  if memo.contains(id) then Some(memo(id)) else
    println(s"(${visited.size}) finding $id")
    // val searchResult = instructions(id).filter(_.ids.intersect(visited).isEmpty).flatMap:
    val searchResult = instructions(id).flatMap:
      case At(p) => Some(p)
      case From(y, v, x) if id == y && !visited(x) =>
        location(x, visited + id).map(_ + v)
      case From(y, v, x) if id == x && !visited(y)=>
        location(y, visited + id).map(_ - v)
      case Between(z, x, y) if id == z && !visited(x) && !visited(y) =>
        for
          p <- location(x, visited + id)
          q <- location(y, visited + id)
        yield between(p, q)
      case Between(z, x, y) if id == x && !visited(z) && !visited(y) =>
        for
          p <- location(y, visited + id)
          q <- location(z, visited + id)
        yield past(p, q)
      case Between(z, x, y) if id == y && !visited(x) && !visited(z) =>
        for
          p <- location(x, visited + id)
          q <- location(z, visited + id)
        yield past(p, q)
      case _ => None
    .headOption

    if searchResult.isEmpty then
      println(s"(${visited.size}) not found: $id")
      None
    else
      val p = searchResult.get
      memo(id) = p
      Some(p)

val ans1 = location("SHOVEL", Set.empty)
val ans2 = location("X", Set.empty)

instructions("X") foreach println
instructions("QRVB") foreach println
// From(X,Point(-39,224),QRVB) <- backwards
// Between(QRVB,PHJDF,KBH)
instructions("PHJDF")


instructions("X") foreach println
instructions("QRVB") foreach println
instructions("PHJDF") foreach println
instructions("KJVT") foreach println
instructions("NNHDMS") foreach println
instructions("KBH") foreach println

location("GP", Set("KBH"))

instructions("GP") foreach println
instructions("GNFV")
instructions("QJM")
instructions("SJCVG")

location("KBH", Set.empty)

//
