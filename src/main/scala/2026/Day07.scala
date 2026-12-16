package `2026`.`07`

// import aoc.Point
import aoc.math.Fraction
import aoc.math.Fraction.*
import scala.math.Fractional.Implicits.infixFractionalOps
import aoc.math.toFrac

case class Point(x: Fraction, y: Fraction):
  def half: Point = this / 2

  infix def -(p: Point) = Point(x - p.x, y - p.y)
  infix def +(p: Point) = Point(x + p.x, y + p.y)
  infix def *(n: Int) = copy(
    x = Fraction(x.numerator * n, x.denominator),
    y = Fraction(y.numerator * n, y.denominator)
  )
  infix def /(n: Int) = copy(
    x = Fraction(x.numerator, x.denominator * n),
    y = Fraction(y.numerator, y.denominator * n)
  )

  def unary_- : Point = Point.origin - this

object Point:
  val origin = Point(Fraction(0,1), Fraction(0,1))

def past(p: Point, q: Point): Point = q + (q - p)
def between(p: Point, q: Point): Point = (p + q) / 2

case class Lit(p: Point) extends Expr
case class Var(name: String) extends Expr // unknowns -- no more lookups for substitution
// unknowns need to be factored out
case class Plus(a: Expr, p: Point) extends Expr
case class Mid(a: Expr, b: Expr) extends Expr
// go from a to b, then go that distance again
// "flip" a across b
case class Flip(a: Expr, b: Expr) extends Expr

sealed trait Expr:
  def reduce: Expr = this match
    case Var(name) => this // TODO: rethink? // unknown stay unknown
    // no need to resolve because this is an unknown
    // that needs to be cancelled out

    // literal evaluations
    case Lit(p) => this
    case Mid(Lit(p), Lit(q)) => Lit(between(p, q))
    case Flip(Lit(p), Lit(q)) => Lit(q * 2 - p)
    case Plus(c: Lit, v) => Lit(c.p + v)

    // degenrate evaluations
    case Plus(a, p) if p.x.numerator == 0 && p.y.numerator == 0 => a.reduce
    case Mid(a, b) if a == b => a.reduce
    case Flip(a, b) if a == b => a.reduce

    // factor out plus
    case Plus(Plus(e, u), v) => Plus(e, v + u).reduce
    case Mid(Plus(a, v), b) => Plus(Mid(a, b), v / 2).reduce
    case Mid(a, Plus(b, v)) => Plus(Mid(a, b), v / 2).reduce
    case Flip(Plus(a, v), b) => Plus(Flip(a, b), -v).reduce
    case Flip(a, Plus(b, v)) => Plus(Flip(a, b), v*2).reduce

    // cancellations
    case Flip(a, Mid(b, c)) if a == b => c.reduce
    case Flip(a, Mid(b, c)) if a == c => b.reduce
    case Mid(Flip(a, b), c) if a == c => b.reduce
    case Mid(a, Flip(b, c)) if a == b => c.reduce

    // case Mid(Flip(a, b), c) => ???
    // case Flip(Mid(a, b), c) => ???

    // exhaust recursive reductions if available
    case Plus(a, v) =>
      val b = a.reduce
      if b == a then this else Plus(b, v).reduce

    case Mid(a, b) =>
      val a2 = a.reduce
      val b2 = b.reduce
      if a == a2 && b == b2 then this
      else Mid(a2, b2).reduce

    case Flip(a, b) =>
      val a2 = a.reduce
      val b2 = b.reduce
      if a == a2 && b == b2 then this
      else Flip(a2, b2).reduce

  end reduce

val input = aoc.util.input(2026, 7)

// val input =
  // """|X is between A and B
  //   |Y is between A and B
  //   |Y is at 5,5""".stripMargin.linesIterator.toList
  // """|X is between A and B
  //   |C is +1,0 from A
  //   |D is +3,0 from B
  //   |Y is between C and D
  //   |Y is at 5,5""".stripMargin.linesIterator.toList
  // """|BAR is at -10,20
  //    |SHOVEL is +1,-2 from BAR
  //    |X is +1,-2 from SHOVEL""".stripMargin.linesIterator.toList



def point(s: String): Point =
  val s"$x,$y" = s
  Point(x.toInt.toFrac, y.toInt.toFrac)


enum Inst:
  case At(p: Point)
  case From(y: String, v: Point, x: String)
  case Between(z: String, x: String, y: String)

  def ids: Set[String] = this match
    case At(p) => Set()
    case From(y, v, x) => Set(y, x)
    case Between(z, x, y) => Set(x, y, z)

import Inst.*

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

def expand(name: String, used: Set[Inst]): (Expr, Set[Inst]) =
  import util.chaining.*
  def recur(inst: Inst, used: Set[Inst]): (Expr, Set[Inst]) = inst match
    case At(p) => Lit(p) -> (used+inst)
    case From(a, v, b) if name == a =>
      expand(b, used + inst).pipe:
        case (b, used) => Plus(b, v) -> used
    case From(a, v, b) if name == b =>
      expand(a, used + inst).pipe:
        case (a, used) => Plus(a, -v) -> used
    case Between(a, b, c) if name == a =>
      expand(b, used + inst).pipe:
        case (b, used) => expand(c, used).pipe:
          case (c, used) => Mid(b, c) -> used
    case Between(a, b, c) if name == b =>
      expand(a, used + inst).pipe:
        case (a, used) => expand(c, used).pipe:
          case (c, used) => Flip(c, a) -> used
    case Between(a, b, c) if name == c =>
      expand(a, used + inst).pipe:
        case (a, used) => expand(b, used).pipe:
          case (b, used) => Flip(b, a) -> used

  val insts = instructions(name).filterNot(used)
  if insts.sizeIs == 0 then Var(name) -> used
  else if insts.sizeIs == 1 then recur(insts(0), used)
  else // if insts.sizeIs == 2 then
    recur(insts(0), used) match
      case (e: Lit, used) => e -> used // other branch discarded
      case (_, used) => recur(insts(1), used)

@main def main(): Unit =
  val (expr, used) = expand("SBD", Set.empty)
  // Plus(
  //   Flip(
  //     Var("BWFQQB"),
  //     Var("HTSPVW")),
  //   Point(-281.toFrac,268.toFrac))

  println(expr)
  println(s"used ${used.size}")
  println(expr.reduce)

  // println:
  //   input.flatMap:
  //     case s"$x is at $p" =>
  //       List(s"$x -- \"$p\"")
  //     case s"$y is $v from $x" =>
  //       List(s"$y -- $x")
  //     case s"$z is between $x and $y" =>
  //       List(
  //         s"$z -- $x[style=dashed]",
  //         s"$z -- $y[style=dashed]"
  //       )
  //   .mkString("graph G {\n", "\n" ,"\n}")


  // val (e, used) = expand("BWFQQB", Set.empty)
  // println(e)
  // println(s"used ${used.size}")
  // println()
  // println(e.reduce)

  // println(expr)
  // Mid(
  //   Flip(Var(B),Lit(Point(5/1,5/1))),
  //   Flip(Var(A),Lit(Point(5/1,5/1)))
  // )

  // Mid(
  //   Plus(
  //     Flip(
  //       Plus(
  //         Var(B),
  //         Point(3/1,0/1)),
  //       Lit(Point(5/1,5/1))),
  //     Point(-1/1,0/1)),

  //   Plus(Flip(Plus(Var(A),Point(1/1,0/1)),Lit(Point(5/1,5/1))),Point(-3/1,0/1)))

  // println(expr._1.reduce)
