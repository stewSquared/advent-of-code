// import aoc.Point
import aoc.math.Fraction
import aoc.math.Fraction.*
import scala.math.Fractional.Implicits.infixFractionalOps
import aoc.math.toFrac


// val input = aoc.util.input(2026, 7)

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
    case Mid(a, b) if a == b => a.reduce
    case Flip(a, b) if a == b => a.reduce

    // factor out plus
    case Plus(Plus(e, u), v) => Plus(e, v + u).reduce
    case Mid(Plus(a, v), b) => Plus(Mid(a, b), v / 2).reduce
    case Mid(a, Plus(b, v)) => Plus(Mid(a, b), v / 2).reduce

    case Flip(Plus(a, v), b) => Plus(Flip(a, b), -v).reduce

    case Flip(a, Plus(b, v)) => Plus(Flip(a, b), v*2).reduce

    // nested mid
    // maybe not needed -- need test cases
    // case Mid(a, Mid(b, c)) if a == c => ???
    // case Mid(Mid(a, b), Mid(c, d)) if b == d => Mid(Mid(a, c), b)
    // nested mid -> flip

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

val example =
  """|X is between A and B
     |C is +1,0 from A
     |D is +3,0 from B
     |Y is between C and D
     |Y is at 5,5""".stripMargin.linesIterator.toList

def point(s: String): Point =
  val s"$x,$y" = s
  Point(x.toInt.toFrac, y.toInt.toFrac)


// TODO if perf requires, us a Map name -> applicable instructions
// maybe parse sooner?
def expand(name: String, available: Set[String]): (Expr, Set[String]) =
  available.collectFirst[(Expr, Set[String])]:
    case inst@s"$a is at $p"      if name == a =>
      Lit(point(p)) -> (available - inst)
    case inst@s"$a is $v from $b" if name == a =>
      val (be, remaining) = expand(b, available - inst)
      Plus(be, point(v)) -> remaining
    case inst@s"$a is $v from $b" if name == b =>
      val (ae, remaining) = expand(a, available - inst)
      Plus(ae, -point(v)) -> remaining
    case inst@s"$a is between $b and $c" if name == a =>
      val (be, remainingB) = expand(b, available - inst)
      val (ce, remainingC) = expand(c, remainingB)
      Mid(be, ce) -> remainingC
    case inst@s"$a is between $b and $c" if name == b =>
      val (ae, remainingA) = expand(a, available - inst)
      val (ce, remainingC) = expand(c, remainingA)
      Flip(ce, ae) -> remainingC
    case inst@s"$a is between $b and $c" if name == c =>
      val (ae, remainingA) = expand(a, available - inst)
      val (be, remainingB) = expand(b, remainingA)
      Flip(be, ae) -> remainingB
  .getOrElse(Var(name) -> available)

val (expr, remaining) = expand("X", input.toSet)


remaining.size

expr.reduce

// val Lit(xPoint) = expr.reduce
// shovelPoint.x.numerator
// shovelPoint.y.numerator

// -256427/64,-567547/128

expand("X", example.toSet)._1
expand("X", example.toSet)._1.reduce

val example2 =
  """|BAR is at -10,20
     |SHOVEL is +1,-2 from BAR
     |X is +1,-2 from SHOVEL""".stripMargin.linesIterator.toList

example2.init

expand("BAR", example2.dropRight(2).toSet)
// Mid(
//   Plus(
//     Flip(
//       Plus(
//         Var(D),
//         Point(10/1,-20/1)),
//       Lit(Point(0/1,0/1))),
//     Point(10/1,-20/1)),
//   Var(D))

expand("BAR", example2.dropRight(2).toSet)._1.reduce
expand("SHOVEL", example2.init.toSet)
expand("SHOVEL", example2.init.toSet)._1.reduce

expand("X", example2.toSet)._1.reduce
// expcted -8,16


// val x = Var("X")
val y = Lit(Point(5.toFrac, 5.toFrac))

// y.p
// val a = Var("A")
val b = Var("B")
// val c = Var("C")
// val d = Var("D")

val v = Point(0.toFrac, 1.toFrac)
val u = Point(0.toFrac, 3.toFrac)

val e = Mid(Plus(Flip(Plus(b,u), y),-v), b)

Mid(Plus(Flip(Plus(b,u), y),-v), b).reduce

e.reduce

Plus(
  Mid(
    Flip(
      Var("B"),
      Lit(Point(5.toFrac,5.toFrac))),
    Var("B")),
  Point(0.toFrac,-1.toFrac)
).reduce

// e.reduce.asInstanceOf[Plus].a
// e.reduce.asInstanceOf[Plus]
//   .a.reduce

// x
// Mid(a, b)
// Mid(Plus(c,-v), b)
// Mid(Plus(Flip(d, y),-v), b)
// Mid(Plus(Flip(Plus(b,u), y),-v), b)
// Mid(Plus(Plus(Flip(b, y), -u), -v), b)
// Mid(Plus(Plus(Flip(b, y), -u), -v), b)
// Mid(Plus(Flip(b, y), -u -v), b)
// Plus(Avg(Past(b, y), b), (-u - v) / 2)
// Plus(y, (-u - v) / 2)

// (y.p * 2) - u - v
// ((y.p * 2) - u - v) / 2



//
