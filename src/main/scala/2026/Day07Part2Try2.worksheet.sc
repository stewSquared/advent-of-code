import aoc.Point

val input = aoc.util.input(2026, 7)

def past(p: Point, q: Point): Point = q + (q - p)

def between(p: Point, q: Point): Point =
  require((p.x - q.x) % 2 == 0, s"diff $p $q must be even")
  require((p.y - q.y) % 2 == 0, s"diff $p $q must be even")
  val x = (p.x + q.x) / 2
  val y = (p.y + q.y) / 2
  Point(x, y)

enum Expr:
  case Lit(p: Point)
  case Var(name: String)
  case Plus(a: Expr, p: Point)
  case Avg(a: Expr, b: Expr)
  case Past(a: Expr, b: Expr) // go from a to b, then go that distance again

  def reduce: Expr = this match
    case Lit(p) => this
    case Var(name) => this // TODO: rethink

    case Plus(c: Lit, v) => Lit(c.p + v)
    case Plus(Plus(e, u), v) => Plus(e, v + u)
    case Plus(a, v) =>
      val b = a.reduce
      if b == a then this else Plus(b, v).reduce

    case Avg(Lit(p), Lit(q)) => Lit(between(p, q))

    case Avg(Lit(p), Plus(a, v)) => ???

    case Avg(x: Var, Plus(y: Var, v: Point)) if x == y =>
      Plus(x, between(Point.origin, v))
    case Avg(Plus(y: Var, v: Point), x: Var) if x == y =>
      Plus(x, between(Point.origin, v))
    case Avg(Plus(x: Var, v: Point), Plus(y: Var, u: Point)) if x == y =>
      Plus(x, between(u, v)) // TODO: verify
    case Avg(x: Var, y: Var) if x == y => x

    case Avg(a, b) =>
      val a2 = a.reduce
      val b2 = b.reduce
      if a == a2 && b == b2 then this
      else Avg(a2, b2).reduce

    case Past(x: Var, Plus(y: Var, v)) if x == y =>
      Plus(x, v*2)
    case Past(Plus(x: Var, v), y: Var) if x == y =>
      Plus(x, -v)
    case Past(Plus(x: Var, v), Plus(y: Var, u)) if x == y =>
      Plus(x, u + u - v - v)
    case Past(x: Var, y: Var) if x == y => x







//
