import util.chaining.*

import aoc.{Interval}

import `2026`.`11`.*

val input = aoc.util.example(2026, 11)

import Cond.*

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

aoc.util.input(2026, 11).size

aoc.util.input(2026, 11).map(Expr.parse).count(_.hasCond)

// aoc.util.input(2026, 11).tap: input =>
//   val exprs = input.map(Expr.parse)

exprs(0)

exprs(0).codomain

exprs(0).codomain
  .flatMap(exprs(1).translate
  )

exprs(0).codomain
  .flatMap(exprs(1).translate)
  .flatMap(exprs(2).translate)

exprs.take(3) foreach println

// PlusIf(48,Lt(460))
// SubFrom(1538)
// SubFromIf(2109,Gt(1055))


exprs.tail.foldLeft(exprs(0).codomain):
  case (codomain, e) =>
    codomain.flatMap(e.translate)

exprs.tail.scanLeft(exprs(0).codomain):
  case (codomain, e) =>
    codomain.flatMap(e.translate)
.foreach(println)


exprs.reverse.foldLeft(List(2026L)):
  case (ns, expr) =>
    ns.filter(n => expr.codomain.exists(_.contains(n)))
      .flatMap(expr.rev).sorted
.sorted.mkString(" ")
.tap(println)


exprs.reverse(0).rev(2026)


exprs.reverse.scanLeft(List(2026L)):
  case (ns, expr) => ns.flatMap(expr.rev).sorted
.foreach(println)

val rev = exprs.reverse

rev(0).rev(2026)


val r2 = rev(0).rev(2026)
  .flatMap(rev(1).rev)
  .flatMap(rev(2).rev)

rev(3).codomain


rev(3)
rev(4).codomain

val r3 = rev(0).rev(2026)
  .flatMap(rev(1).rev)
  .flatMap(rev(2).rev)
  .flatMap(rev(3).rev)

r3
r3.filter(n => rev(4).codomain.exists(_.contains(n))
)

r3.flatMap(rev(4).rev)
r3.filter(n => rev(4).codomain.exists(_.contains(n)))
  .flatMap(rev(4).rev)

rev(4)


rev(0).rev(2026)
  .flatMap(rev(1).rev)
  .flatMap(rev(2).rev)
  .flatMap(rev(3).rev)
  .flatMap(rev(4).rev)

rev(4).codomain

// List(2026)
// List(2385)
// List(2384, 2385)
// List(2384, 2385)
// List(2380, 2381, 2384, 2385)
// List(2380, 2383, 2384)
// List(2380, 2383, 2384, 2389, 2390, 2393)
// List(1544, 1547, 1548, 1553, 1554, 1557)
// List(1544, 1547, 1548, 1553, 1554, 1555, 1556, 1561, 1562, 1565)
// List(1031, 1034, 1035, 1040, 1041, 1042, 1043, 1048, 1049, 1052)
// List(1031, 1034, 1035, 1040, 1041, 1042, 1043, 1048, 1049, 1052, 1057, 1060, 1061, 1066, 1067, 1068, 1069, 1074, 1075, 1078)
// List(460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507)
// List(412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507)


val a = SubFromIf(4769, Lt(2385))
val b = PlusIf(-1, Lt(2384))
val c = SubFromIf(4765, Lt(2384))

a.rev(2026 + 359)
a.codomain

a.rev(2026 + 359)
  .flatMap(b.rev)

b

a.codomain
a.codomain.map(_.shift(-1))
b.codomain

a.rev(2026 + 359)
  .flatMap(c.rev)

c.codomain


// 412
// 415
// 416
// 421 422 423 424
// 429 430
// 433
// 438
// 441 442
// 447 448 449 450
// 455 456
// 459 460
// 463 464
// 469 470 471 472
// 477 478
// 481
// 486
// 489 490
// 495 496 497 498
// 503 504
// 507


exprs.reverse.foldLeft(List(2026L)):
  case (ns, expr) => ns.flatMap(expr.rev).distinct
.size


// acc = 4769 - acc if acc < 2385
// val a = SubFromIf(4769, Lt(2385))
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

// val b = PlusIf(-1, Lt(2384))
b.rev(2385)
b.rev(2384)
b.rev(2383)
b.rev(2382)

// acc = 4765 - acc if acc < 2382
// >= 2382: 2384, 2385
// < 2382: 2381, 2380
// 2384, 2381 lead to 2384
// 2385, 2380 lead to 2385
// val c = SubFromIf(4765, Lt(2384))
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
