// import aoc.Point
import aoc.math.Fraction
import aoc.math.Fraction.*
import scala.math.Fractional.Implicits.infixFractionalOps

val input = aoc.util.input(2026, 7)

case class Point(x: Fraction, y: Fraction):
  def half: Point = this / 2

  infix def -(p: Point) = Point(x + p.x, y + p.y)
  infix def +(p: Point) = Point(x - p.x, y - p.y)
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
case class Flip(a: Expr, b: Expr) extends Expr // go from a to b, then go that distance again

sealed trait Expr:
  def reduce: Expr = this match
    case Lit(p) => this
    case Var(name) => this // TODO: rethink? // unknown stay unknown

    case Plus(c: Lit, v) => Lit(c.p + v)
    case Plus(Plus(e, u), v) => Plus(e, v + u)
    case Plus(a, v) =>
      val b = a.reduce
      if b == a then this else Plus(b, v).reduce

    // trivial evaluations
    case Mid(Lit(p), Lit(q)) => Lit(between(p, q))
    case Mid(x: Var, y: Var) if x == y => x

    // factor out unknown
    case Mid(x: Var, Plus(y: Var, v: Point)) if x == y =>
      Plus(x, v.half)
    case Mid(Plus(y: Var, v: Point), x: Var) if x == y =>
      Plus(x, v.half)
    case Mid(Plus(x: Var, v: Point), Plus(y: Var, u: Point)) if x == y =>
      Plus(x, between(u, v))

    // factor out plus
    case Mid(a, Plus(b, v)) => Plus(Mid(a, b), v / 2)
    case Mid(Plus(a, v), b) => Plus(Mid(a, b), v / 2)
    case Mid(Plus(a, v), Plus(b, u)) => Plus(Mid(a, b), between(v, u))

    // nested mid
    // case Mid(a, Mid(b, c)) if a == c => ???
    // case Mid(Mid(a, b), Mid(c, d)) if b == d => Mid(Mid(a, c), b)
    // nested mid -> flip

    // exhaust recursive reductions if available
    case Mid(a, b) =>
      val a2 = a.reduce
      val b2 = b.reduce
      if a == a2 && b == b2 then this
      else Mid(a2, b2).reduce

    case Flip(x: Var, Plus(y: Var, v)) if x == y =>
      Plus(x, v*2)
    case Flip(Plus(x: Var, v), y: Var) if x == y =>
      Plus(x, -v)
    case Flip(Plus(x: Var, v), Plus(y: Var, u)) if x == y =>
      Plus(x, u + u - v - v)
    case Flip(x: Var, y: Var) if x == y => x

  end reduce

// import Expr.*

"""X is between A and B
C is +1,0 from A
D is +3,0 from B
Y is between C and D
Y is at 5,5"""

val x = Var("X")
val y = Lit(Point(5,5))
y.p
val a = Var("A")
val b = Var("B")
val c = Var("C")
val d = Var("D")

val v = Point(0, 1)
val u = Point(0, 3)

x
Mid(a, b)
Mid(Plus(c,-v), b)
Mid(Plus(Flip(d, y),-v), b)
Mid(Plus(Flip(Plus(b,u), y),-v), b)
Mid(Plus(Plus(Flip(b, y), -u), -v), b)
Mid(Plus(Plus(Flip(b, y), -u), -v), b)
Mid(Plus(Flip(b, y), -u -v), b)
// Plus(Avg(Past(b, y), b), (-u - v) / 2)
// Plus(y, (-u - v) / 2)

(y.p * 2) - u - v
// ((y.p * 2) - u - v) / 2



//
