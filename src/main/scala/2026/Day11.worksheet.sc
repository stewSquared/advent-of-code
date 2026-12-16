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

// TODO, debug this.

// 112: 4176 to 69711 65536 PlusIf(-4978,Lt(25931))
// 111: 9154 to 69711 60558 SubFrom(78739)

// 112: 4176..69711 65536 1 PlusIf(-4978,Lt(25931))
// 111: 9154..74689 65536 1 SubFrom(78739)

// 147: 5540 to 5571 32 SubFromIf(11079,Lt(5540))
// 146: 5508 to 5571 64 Plus(170)



// 55: -849892319..669874556 1519766876 1 SubFromIf(1366803366,Gt(680839583)

// val min = -849892319L
// val max = 669874556L
// val range = Interval(min, max)
// 1519766876 1

// val x = 1366803366L
// val y = 680839583L
// val expr = SubFromIf(x,Gt(y))

// expr.rev(min)
// expr.rev(max)

// val modded = Interval(expr.rev(max).last, expr.rev(min).last)

// modded.min - range.max
// modded.union(range)
// range.union(modded)

aoc.util.input(2026, 11).size

aoc.util.input(2026, 11).map(Expr.parse).count(_.hasCond)

// aoc.util.input(2026, 11).tap: input =>
//   val exprs = input.map(Expr.parse)

                                                       Interval(-27145385643242L, 109324053438039L)
                                     Interval(-62061650028891L, -28303994269999L)
                   Interval(-95730952497232L, -62254128407297L)
Interval(-164311894616387L, -96230766498852L)


val n1 = Interval(2240056247L, 4894800591L)
val n2 = Interval(947314594L, 2216694597L)
val n3 = Interval(-599506535L, 931225367L)

// val x1 = Interval(685963504L, 2216695406L)
// val y2 = Interval(-599505726L, 669874277L)
// val e2 = PlusIf(-2845880259,Gt(2223012883))

val x = 153029444L
val y = 2293495899L
val e = PlusIf(x,Gt(y))

e.rev(n1)
e.rev(n2)
e.rev(n3)

// (range.min <= y)
// (range.max > y + x)

// copied
e.rev(n1.min)
e.rev(y)

// ignored
y + 1
y + x + 1

// modded
e.rev(y + x + 1)
e.rev(n1.max)


val r1 = e.rev(n1).head
r1.min
r1.max

val r2 = e.rev(n2).head
val r3 = e.rev(n3).head


r2.max > r2.min
r3.max > r2.min

r2.min
r2.max


r1.union(r2)


// -599506535..4741771147 SubFromIf(-1302588740,Lt(-633087219))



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


(1L to 20).flatMap(Plus(20).rev)
Plus(20).rev(Interval[Long](1, 20))


(1L to 20).flatMap(SubFrom(20).rev)
SubFrom(20).rev(Interval[Long](1, 20))


// (1L to 20).flatMap(SubFromIf(20, Lt(10)).rev)
// (1L to 20).flatMap(SubFromIf(20, Lt(10)).rev).sorted

// SubFromIf(20, Lt(10)).rev(Interval[Long](1, 20))

// Interval[Long](1, 20).copy(max = 10L - 1).flip.shift(20)
// Interval[Long](1, 20).flip.shift(20)


// SubFromIf(20, Lt(10)).rev(Interval(1, 20))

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


// val r2 = rev(0).rev(2026)
//   .flatMap(rev(1).rev)
//   .flatMap(rev(2).rev)

// rev(3).codomain


// rev(3)
// rev(4).codomain

// val r3 = rev(0).rev(2026)
//   .flatMap(rev(1).rev)
//   .flatMap(rev(2).rev)
//   .flatMap(rev(3).rev)

// r3
// r3.filter(n => rev(4).codomain.exists(_.contains(n))
// )

// r3.flatMap(rev(4).rev)
// r3.filter(n => rev(4).codomain.exists(_.contains(n)))
//   .flatMap(rev(4).rev)

// rev(4)


// rev(0).rev(2026)
//   .flatMap(rev(1).rev)
//   .flatMap(rev(2).rev)
//   .flatMap(rev(3).rev)
//   .flatMap(rev(4).rev)

// rev(4).codomain

// List(2026)
// List(2385)
// List(2384, 2385)
// List(2384,       2385)
// List(2380, 2381, 2384, 2385)
// List(2380, 2383, 2384)
// List(2380, 2383, 2384, 2389, 2390, 2393)
// List(1544, 1547, 1548, 1553, 1554, 1557)
// List(1544, 1547, 1548, 1553, 1554, 1555, 1556, 1561, 1562, 1565)
// List(1031, 1034, 1035, 1040, 1041, 1042, 1043, 1048, 1049, 1052)
// List(1031, 1034, 1035, 1040, 1041, 1042, 1043, 1048, 1049, 1052, 1057, 1060, 1061, 1066, 1067, 1068, 1069, 1074, 1075, 1078)
// List(460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507)
// List(412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507)

exprs.reverse.scanLeft(List(2026L)):
  case (ns, expr) => ns.flatMap(expr.rev)
.foreach(println)



// List(2026)
rev(0).rev(2026)
// List(2385)
// List(2385, 2384)
// List(2385,       2384)
// List(2385, 2380, 2384, 2381)
// List(2384, 2380, 2383)

List(2384, 2380, 2383)
rev(5).rev(2384)
rev(5).rev(2380)
rev(5).rev(2383)

// List(2384,       2380,       2383)
// List(2384, 2389, 2380, 2393, 2383, 2390)
// List(1553, 1548, 1557, 1544, 1554, 1547)

List(1553, 1548, 1557, 1544, 1554, 1547)
  .map(rev(7).rev(_))

List(List(1553, 1561), List(1548, 1556), List(1565), List(1544), List(1554, 1562), List(1547, 1555))

// List(1553,       1548,       1557, 1544, 1554,       1547)
// List(1553, 1561, 1548, 1556, 1565, 1544, 1554, 1562, 1547, 1555)
// List(1040, 1048, 1035, 1043, 1052, 1031, 1041, 1049, 1034, 1042)

// List(1040, 1069, 1048, 1061, 1035, 1074, 1043, 1066, 1052, 1057, 1031, 1078, 1041, 1068, 1049, 1060, 1034, 1075, 1042, 1067)

// List(498, 469, 490, 477, 503, 464, 495, 472, 486, 481, 507, 460, 497, 470, 489, 478, 504, 463, 496, 471)

// List(498, 450, 469, 421, 490, 442, 477, 429, 503, 455, 464, 416, 495, 447, 472, 424, 486, 438, 481, 433, 507, 459, 460, 412, 497, 449, 470, 422, 489, 441, 478, 430, 504, 456, 463, 415, 496, 448, 471, 423)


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
