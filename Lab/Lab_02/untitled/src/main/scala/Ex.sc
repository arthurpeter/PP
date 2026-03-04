import scala.annotation.tailrec
// 2.1.1

def apply(n: Int, f: Int => Int): Int = {
  f(n)
}

// 2.1.2

def doubler(): Int => Int = {
  (x: Int) => x * 2
}

// 2.1.3

def trycatch(t: Int => Int, c: Int => Int)(x: Int): Int = {
  if (t(x) == 0) {
    c(x)
  } else {
    t(x)
  }
}

// 2.1.4

def realtrycatch(t: => Int, c: => Int): Int  = {
  if (t == 0) {
    c
  } else {
    t
  }
}

// 2.2.1

def foldWith(op: (Int, Int) => Int)(start: Int, stop: Int): Int = {
  @tailrec
  def tail_fold(current: Int, accumulator: Int): Int = {
    if (current > stop) accumulator
    else tail_fold(current + 1, op(current, accumulator))
  }

  tail_fold(start, 0)
}

foldWith(_ + _)(1, 10)

// 2.2.2

def foldConditional(op: (Int, Int) => Int, p: Int => Boolean)(start: Int, stop: Int): Int = {
  @tailrec
  def tail_fold(current: Int, accumulator: Int): Int = {
    if (current > stop) accumulator
    else if (p(current)) tail_fold(current + 1, op(current, accumulator))
    else tail_fold(current + 1, accumulator)
  }

  tail_fold(start, 0)
}

foldConditional(_ + _, _ % 2 == 0)(1, 10)

// 2.2.3

def foldMap(op: (Int, Int) => Int, f: Int => Int)(start: Int, stop: Int): Int = {
  def mappedOp(a: Int, b: Int): Int = op(f(a), b)

  foldWith(mappedOp)(start, stop)
}

foldMap(_ + _, _ * 2)(1, 10)

// 2.3.1

def multiply(x: Int)(y: Int): Int = x * y

multiply(5)(3)

// 2.3.2

def compare(x: Int)(y: Int)(z: Int): Int = {
  if (x > y && x > z)
    x
  else if (y > x && y > z)
    y
  else
    z
}

// 2.4.1

def shiftOY(line: Double => Double, delta_y: Double): Double => Double = {
  x => line(x) + delta_y
}

// 2.4.2

def shiftOX(line: Double => Double, delta_x: Double): Double => Double = {
  x => line(x - delta_x)
}

// 2.4.3

def intersect(line1: Double => Double, line2: Double => Double)(start: Int, stop: Int): Boolean = {
  (start to stop).exists { x =>
    val y1 = line1(x)
    val y2 = line2(x)
    y1 == y2
  }
}

intersect(x => x * 2 + 1, x => -x * 3 + 6)(-10, 10)