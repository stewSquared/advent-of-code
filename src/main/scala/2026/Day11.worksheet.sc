import aoc.{Point, Area, Dir}

val input = aoc.util.example(2026, 11)

val ans1 = input.foldLeft(2026L):
  case (acc, s"acc = acc + $x if acc < $y") =>
    if acc < y.toLong then acc + x.toLong else acc
  case (acc, s"acc = acc + $x if acc > $y") =>
    if acc > y.toLong then acc + x.toLong else acc
  case (acc, s"acc = $x - acc if acc < $y") =>
    if acc < y.toLong then x.toLong - acc else acc
  case (acc, s"acc = $x - acc if acc > $y") =>
    if acc > y.toLong then x.toLong - acc else acc
  case (acc, s"acc = acc + $x") => acc + x.toLong
  case (acc, s"acc = $x - acc") => x.toLong - acc

enum Cond:
  case Gt(y: Long)
  case Lt(y: Long)

import Cond.*

sealed trait Expr:
  def rev(result: Long): List[Long] = this match
    case Plus(x) => List(result - x)
    case SubFrom(x) => List(x - result)
    case SubFromIf(x, Lt(y)) => List(
      Option.when(result >= y)(result),
      Option.when(result > x - y)(x - result)
    ).flatten
    case PlusIf(x, Lt(y)) => List(
      Option.when(result >= y)(result),
      Option.when(result < y + x)(result - x)
    ).flatten
    case PlusIf(x, Gt(y)) => List(
      Option.when(result <= y)(result),
      Option.when(result > y + x)(result - x)
    ).flatten
    case SubFromIf(x, Gt(y)) => List(
      Option.when(result <= y)(result),
      Option.when(result < x - y)(x - result)
    ).flatten

case class Plus(x: Long) extends Expr:
  def when(cond: Cond) = PlusIf(x, cond)

case class SubFrom(x: Long) extends Expr:
  def when(cond: Cond) = SubFromIf(x, cond)

case class PlusIf(x: Long, cond: Cond) extends Expr
case class SubFromIf(x: Long, cond: Cond) extends Expr

val exprs = input.collect:
  case s"acc = acc + $x if acc < $y" =>
    PlusIf(x.toLong, Lt(y.toLong))
  case s"acc = acc + $x if acc > $y" =>
    PlusIf(x.toLong, Gt(y.toLong))
  case s"acc = $x - acc if acc < $y" =>
    SubFromIf(x.toLong, Lt(y.toLong))
  case s"acc = $x - acc if acc > $y" =>
    SubFromIf(x.toLong, Gt(y.toLong))
  case s"acc = acc + $x" =>
    Plus(x.toLong)
  case s"acc = $x - acc" =>
    SubFrom(x.toLong)

exprs.reverse.foldLeft(List(2026L)):
  case (ns, expr) => ns.flatMap(expr.rev).distinct
.size


// acc = 4769 - acc if acc < 2385
val a = SubFromIf(4769, Lt(2385))
// acc = acc + -1 if acc < 2384
a.rev(2385)
a.rev(2384)
a.rev(2386)

// result == prev + x
// if prev < y
// if y > prev
// prev == result - x
// y > result - x
// y + x > result
// y + x - 1 > result

val b = PlusIf(-1, Lt(2384))
b.rev(2385)
b.rev(2384)
b.rev(2383)
b.rev(2382)

// acc = 4765 - acc if acc < 2382
// >= 2382: 2384, 2385
// < 2382: 2381, 2380
// 2384, 2381 lead to 2384
// 2385, 2380 lead to 2385
val c = SubFromIf(4765, Lt(2384))
c.rev(2384)
c.rev(2385)




// 2026 = acc + -359
2026 + 359
// 2385

// acc = 4769 - acc if acc < 2385
// 2385 via 4769-2384 or 2385
List(2384, 2385)

// acc = acc + -1 if acc < 2384
List(2384, 2385)

// acc = 4765 - acc if acc < 2382
// >= 2382: 2384, 2385
// < 2382: 2381, 2380
// 2384, 2381 lead to 2384
// 2385, 2380 lead to 2385

List(2384, 2381, 2385, 2380)


// 4765 - 2381
// 4765 - 2380



// acc = acc + 1 if acc > 2380

// acc = 4773 - acc if acc > 2385


// subtract 1 branch not possible
//


// 2026 = acc + -359
// acc = 2026 + 359
// 2026 + 359

// acc = 4769 - acc if acc < 2385

// 2385 = 4769 - acc if acc < 2385

// if x < 2385 then 4769-x else 2385

// var x = 2387
// 4769 - x == 2385
// 4769 - x

// if x < 2385 then 4769-x else x

// acc was either the same (and >= 2385) OR
// acc was the result of subtracting prev from 4769
// in which case prev = 4769-acc and < 2385




// acc == 4769-prev
// prev = 4769-acc

// if acc is currently anything >= 2385
// then previous value was also acc



// two possibilities when acc is 2385:
// x >= 2385
// x == 2384
// if the acc is anything other than the else branch

// acc = 4769 - acc if acc < 2385
// acc = 4769 - acc if acc < 2385
//


//
