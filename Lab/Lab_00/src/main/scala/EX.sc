// 1.1.1

def fact (n: Int): Int = {
  def aux_fact(n: Int, acc: Int): Int = {
    if (n <= 1) acc
    else aux_fact(n - 1, acc * n)
  }
  aux_fact(n, 1)
}

// 1.1.2

def gcd(a: Int, b: Int): Int = {
  def gcdHelper(x: Int, y: Int): Int = {
    if (y == 0) x
    else gcdHelper(y, x % y)
  }

  gcdHelper(Math.abs(a), Math.abs(b))
}

// 1.1.3

def sumSquares(n: Int): Int = {
  def sumSquaresHelper(acc: Int, i: Int): Int = {
    if (i > n) acc
    else sumSquaresHelper(acc + i * i, i + 1)
  }

  sumSquaresHelper(0, 1)
}

// 1.1.4

def sumNats(start: Int, stop: Int): Int = {
  if (start > stop) 0
  else start + sumNats(start + 1, stop)
}

def tailSumNats(start: Int, stop: Int): Int = {
  def tailSumNatsHelper(acc: Int, current: Int): Int = {
    if (current > stop) acc
    else tailSumNatsHelper(acc + current, current + 1)
  }

  tailSumNatsHelper(0, start)
}

// 1.1.5

def sumPrimes(start: Int, stop: Int): Int = {
  def isPrime(n: Int): Boolean = {
    if (n <= 1) false
    else if (n == 2) true
    else !(2 to Math.sqrt(n).toInt).exists(x => n % x == 0)
  }

  (start to stop).filter(isPrime).sum
}

// 1.1.6

def subtractRange1(x: Int, start: Int, stop: Int): Int = {
  def subtractHelper(acc: Int, current: Int): Int = {
    if (current > stop) acc
    else subtractHelper(acc - current, current + 1)
  }

  subtractHelper(x, start)
}

// 1.1.7

def subtractRange2(x: Int, start: Int, stop: Int): Int = {
  def subtractHelper(current: Int): Int = {
    if (current > stop) x
    else current - subtractHelper(current + 1)
  }

  subtractHelper(start + 1)
}

// 1.2.1

def improve(xn: Double, a: Double): Double = {
  0.5 * (xn + a / xn)
}

// 1.2.2

def nthGuess(n: Int, a: Double): Double = {
  def nthGuessHelper(current: Int, xn: Double): Double = {
    if (current == n) xn
    else nthGuessHelper(current + 1, improve(xn, a))
  }

  nthGuessHelper(1, 1.0) // Start with x0 = 1
}

// 1.2.3

import scala.math._

def acceptable(xn: Double, a: Double): Boolean = {
  abs(xn * xn - a) <= 0.001
}

// 1.2.4

def mySqrt(a: Double): Double = {
  def improve(xn: Double): Double = {
    0.5 * (xn + a / xn)
  }

  def acceptable(xn: Double): Boolean = {
    abs(xn * xn - a) <= 0.001
  }

  def tailSqrt(estimate: Double): Double = {
    if (acceptable(estimate)) estimate
    else tailSqrt(improve(estimate))
  }

  tailSqrt(1.0)
}
