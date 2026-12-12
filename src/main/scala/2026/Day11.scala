package `2026`.`11`

import aoc.{Interval}

import util.chaining.*

enum Cond:
  case Gt(y: Long)
  case Lt(y: Long)

import Cond.*

sealed trait Expr:

  def hasCond = this match
    case Plus(x) => false
    case SubFrom(x) => false
    case PlusIf(x, cond) => true
    case SubFromIf(x, cond) => true

  // TODO: verify this identity
  // range.flip.shift(x) == range.shift(x).flip

  def rev(range: Interval[Long]): List[Interval[Long]] = this match
    // case Plus(x) => List(range.shift(-x))
    // case SubFrom(x) => List(range.flip.shift(x))
    // case SubFromIf(x, Lt(y)) =>
    //   range.takeUntil(y - 1).flip.shift(x).union
    //     range.dropUntil(y)

    case Plus(x) => List(range.shift(-x))
    case SubFrom(x) => List(Interval(this.rev(range.min).head, this.rev(range.max).head))
    case SubFromIf(x, Lt(y)) =>
      if range.min >= y then List(range)
      else if range.max < y then SubFrom(x).rev(range)
      else
        val subbed = SubFrom(x).rev(range.copy(max = y - 1)).head
        val copied = range.copy(min = y)
        subbed.union(copied)
    case SubFromIf(x, Gt(y)) =>
      if range.max <= y then List(range)
      else if range.min > y then SubFrom(x).rev(range)
      else
        val subbed = SubFrom(x).rev(range.copy(min = y + 1)).head
        val copied = range.copy(max = y)
        subbed.union(copied)
    case PlusIf(x, Lt(y)) =>
      if range.min >= y then List(range)
      else if range.max < y then Plus(x).rev(range)
      else
        val subbed = Plus(x).rev(range.copy(max = y - 1)).head
        val copied = range.copy(min = y)
        subbed.union(copied)
    case PlusIf(x, Gt(y)) =>
      if range.max <= y then List(range)
      else if range.min > y then Plus(x).rev(range)
      else
        val subbed = Plus(x).rev(range.copy(min = y + 1)).head
        val copied = range.copy(max = y)
        subbed.union(copied)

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

  def translate(range: Interval[Long]): List[Interval[Long]] = this match
    case Plus(x) => List(range.shift(x))
    case SubFrom(x) => List(Interval(x - range.max, x - range.min))
    case PlusIf(x, Gt(y)) => List.from:
        for
          gt <- range.shift(x).intersect(Interval(y+1, Long.MaxValue))
          le <- range.intersect(Interval(Long.MinValue, y))
        yield gt.union(le)
      .flatten
    case PlusIf(x, Lt(y)) =>
      List.from:
        for
          lt <- range.shift(x).intersect(Interval(Long.MinValue, y-1))
          ge <- range.intersect(Interval(y, Long.MaxValue))
        yield lt.union(ge)
      .flatten
    case SubFromIf(x, Gt(y)) =>
      List.from:
        for
          gt <- SubFrom(x).translate(range).head.intersect(Interval(y+1, Long.MaxValue))
          le <- range.intersect(Interval(Long.MinValue, y))
        yield gt.union(le)
      .flatten
    case SubFromIf(x, Lt(y)) =>
      List.from:
        for
          lt <- SubFrom(x).translate(range).head.intersect(Interval(Long.MinValue, y-1))
          ge <- range.intersect(Interval(y, Long.MaxValue))
        yield lt.union(ge)
      .flatten

  def nonOutputs: Option[Interval[Long]] = this match
    case Plus(x) => None
    case SubFrom(x) => None
    case PlusIf(x, Lt(y)) => Some(Interval((y + x), (y - 1)))
    case PlusIf(x, Gt(y)) => Some(Interval((y + 1), (y + x)))
    case SubFromIf(x, Lt(y)) =>
      Some(Interval(Long.MinValue, (y-1).min(x - y)))
    case SubFromIf(x, Gt(y)) =>
      Some(Interval((y+1).max(x - y), Long.MaxValue))

  def codomain: List[Interval[Long]] = this match
    case Plus(x) => List(Interval(Long.MinValue, Long.MaxValue))
    case SubFrom(x) => List(Interval(Long.MinValue, Long.MaxValue))
    case PlusIf(x, Lt(y)) =>
      Interval(Long.MinValue, y + x - 1)
        .union(Interval(y, Long.MaxValue))
    case PlusIf(x, Gt(y)) =>
      Interval(Long.MinValue, y)
        .union(Interval(y + x + 1, Long.MaxValue))
    case SubFromIf(x, Lt(y)) => List(
      Interval(y.min(x - y + 1), Long.MaxValue)
    )
    case SubFromIf(x, Gt(y)) => List(
      Interval(Long.MinValue, y.max(x - y - 1))
    )

object Expr:
  def parse(raw: String): Expr = raw match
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

case class Plus(x: Long) extends Expr:
  def when(cond: Cond) = PlusIf(x, cond)

case class SubFrom(x: Long) extends Expr:
  def when(cond: Cond) = SubFromIf(x, cond)

case class PlusIf(x: Long, cond: Cond) extends Expr
case class SubFromIf(x: Long, cond: Cond) extends Expr

@main def main(): Unit =
  val input = aoc.util.input(2026, 11)

  // val ans1 = input.foldLeft(2026L):
  //   case (acc, s"acc = acc + $x if acc < $y") =>
  //     if acc < y.toLong then acc + x.toLong else acc
  //   case (acc, s"acc = acc + $x if acc > $y") =>
  //     if acc > y.toLong then acc + x.toLong else acc
  //   case (acc, s"acc = $x - acc if acc < $y") =>
  //     if acc < y.toLong then x.toLong - acc else acc
  //   case (acc, s"acc = $x - acc if acc > $y") =>
  //     if acc > y.toLong then x.toLong - acc else acc
  //   case (acc, s"acc = acc + $x") => acc + x.toLong
  //   case (acc, s"acc = $x - acc") => x.toLong - acc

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

  val ans2 = exprs.reverse.scanLeft(List(Interval(2026L, 2026L))):
    case (ns, expr) =>
      println(s"$expr $ns")
      ns.flatMap(expr.rev)
  .take(50)
  .tapEach(println)
  .last
  .size

  // val ans2 = exprs.zipWithIndex.reverse.take(50).scanLeft(List(2026L)):
  //   case (ns, (expr, i)) =>
  //     // println(s"$i: possibilities: ${ns.size}")
  //     ns.flatMap(expr.rev).sorted
  // .takeWhile(_.length < 100)
  // .tapEach(vec => println(vec))
  // .last
  // .distinct.size

  println(ans2)
