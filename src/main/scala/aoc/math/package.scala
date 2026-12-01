package aoc.math

import scala.collection.immutable.NumericRange
import scala.math.Integral.Implicits.infixIntegralOps
import scala.math.Ordering.Implicits.infixOrderingOps


def gcf(a: Int, b: Int): Int =
  if b == 0 then a else gcf(b, a % b)

def lcm[N : Integral](a: N, b: N): N =
  a * b / gcf(a, b)

def lcmN[N : Integral](a: N, as: N*): N =
  as.fold(a)(lcm)

def gcf[N : Integral](a: N, b: N): N =
  if b == 0 then a.abs else gcf(b, a % b)

def gcfN[N : Integral](a: N, as: N*): N =
  as.fold(a)(gcf)

def factorial(n: Int): BigInt =
  (2 to n).foldLeft(BigInt(1))(_ * _)

def primeFactors[N](n: N)(using N: Integral[N]): List[N] =
  require(n != N.zero, "0 has infinite factors")
  def loop(n: N, k: N): List[N] =
    if n == N.one then Nil
    else if n % k == N.zero then k :: loop(n/k, k)
    else loop(n, k + N.one)
  loop(n.abs, k = N.fromInt(2))

def properDivisors[N : Integral](n: N): List[N] =
  val factors = primeFactors(n)
  for
    k <- (0 until factors.length).toList
    ps <- factors.combinations(k)
  yield ps.product
