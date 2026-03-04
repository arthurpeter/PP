import scala.annotation.tailrec
// 3.1.1

@tailrec
def atLeastk(k: Int, l: List[Int]): Boolean = {
  l match {
    case _ :: _ if k <= 0 => true // If k is non-positive, any list will have at least k elements
    case _ :: tail => atLeastk(k - 1, tail) // Recursively check the tail of the list with k decremented
    case Nil => false // If the list is empty, return false
  }
}

@tailrec
def atLeastkPred(pred: Int => Boolean)(k: Int, l: List[Int]): Boolean = {
  // Using pattern matching and predicate to check if the list has at least k elements satisfying the predicate
  l match {
    case head :: tail if pred(head) => // If the predicate is satisfied for the head element
      if (k == 1) true // If only one element is required and the head satisfies the predicate, return true
      else atLeastkPred(pred)(k - 1, tail) // Recursively check the tail with k decremented
    case _ :: tail => atLeastkPred(pred)(k, tail) // If the head doesn't satisfy the predicate, check the tail
    case Nil => false // If the list is empty, return false
  }
}

val list = List(1, 2, 3, 4, 5)
println(atLeastk(3, list)) // Output: true (list has at least 3 elements)
println(atLeastkPred(_ > 3)(2, list))

// 3.1.2

def take(n: Int, l: List[Int]): List[Int] = {
  if (n <= 0) {
    Nil
  } else {
    l match {
      case Nil => Nil
      case head :: tail => head :: take(n - 1, tail)
    }
  }
}

println(take(3, List(1, 2, 3, 4, 5)))

// 3.1.3

@tailrec
def drop(n: Int, l: List[Int]): List[Int] = {
  if (n <= 0) {
    l
  } else {
    l match {
      case Nil => Nil
      case _ :: tail => drop(n - 1, tail)
    }
  }
}

println(drop(3, List(1, 2, 3, 4, 5)))

// 3.1.4

def takeP(p: Int => Boolean)(l: List[Int]): List[Int] = {
  l match {
    case Nil => Nil
    case head :: tail if p(head) => head :: takeP(p)(tail)
    case _ :: tail => takeP(p)(tail)
  }
}

println(takeP(_ % 2 == 0)(List(1, 2, 3, 4, 5)))

// 3.1.5

def part(p: Int => Boolean)(l: List[Int]): (List[Int], List[Int]) = {
  l match {
    case Nil => (Nil, Nil)
    case head :: tail if p(head) =>
      val (satisfies, doesNotSatisfy) = part(p)(tail)
      (head :: satisfies, doesNotSatisfy)
    case head :: tail =>
      val (satisfies, doesNotSatisfy) = part(p)(tail)
      (satisfies, head :: doesNotSatisfy)

  }
}

println(part(_%2 == 0)(List(1,2,3,4,5,6)))

def rev(l: List[Int]): List[Int] = {
  l.foldLeft(List[Int]())((acc, elem) => elem :: acc)
}

println(rev(List(1,2,3,4,5,6)))

// 3.2.1

type Str = List[Char]
val l: List[Str] = List("matei@gmail.com", "mihai@gmail.com", "tEst@mail.com", "email@email.com", "short@ax.ro").map(x => x.toList)

def remUpper(list: List[Str]): List[Str] = {
  list.map(_.filter(!_.isUpper))
}

println(remUpper(l))

// 3.2.2

def longer(k: Int, list: List[Str]): List[Str] = {
  list.filter(_.length <= k)
}

println(longer(11, l))

// 3.2.3

def howMany(k: Int)(list: List[Str]): Int = {
  list.foldRight(List[Str]())((elem, acc) => if (elem.length > k) elem :: acc else acc).length
}

println(howMany(11)(l))

// 3.2.4

def mySplit(l: Str, sep: Char): List[Str] = {
  l.foldRight(List(List.empty[Char])) ( (char, acc) =>
    if (char == sep) List.empty[Char] :: acc
    else (char :: acc.head) :: acc.tail
  ).filter(_.nonEmpty)
}

val inputString: Str = "hello world, how are you?".toList
val delimiter: Char = ' '

println(mySplit(inputString, delimiter))

// 3.2.5

def domains(list: List[Str]): List[Str] = {
  def extractDomain(email: List[Char]): Str = {
    val parts = mySplit(email, '@')
    if (parts.length == 2) {
      val parts2 = mySplit(parts(1), '.')
      if (parts2.length == 2) parts2.head
      else Nil
    }
    else Nil
  }
  list.foldRight(List[Str]())((email, acc) =>
  extractDomain(email) :: acc)
}

println(domains(l))

// 3.3.1

type Gradebook = List[(Str,Int)]
val gradebook: Gradebook = List((List('G'),3), (List('F'), 10), (List('M'),6), (List('P'),4), (List('A'), 8), (List('C'), 9))

def increment(g: Gradebook, p: (Str, Int) => Boolean): Gradebook =
  g.map { case (name, grade) => if (p(name, grade) && grade < 10) (name, grade + 1) else (name, grade) }

println(increment(gradebook, (_, grade) => grade >= 5))

// 3.3.2

def average(g: Gradebook): Double = {
  val total : Int = g.foldRight(0)((student, acc) => acc + student._2)
  total.toDouble / g.length
}

println(average(gradebook))

// 3.3.3

def pass(g: Gradebook): List[Str] = {
  g.filter { case (_, grade) => grade >= 5 }
    .map { case (name, _) => name }
}

println(pass(gradebook))

// 3.3.4

def mergeSort(l: Gradebook): Gradebook = {
  def merge(u: Gradebook, v: Gradebook): Gradebook = (u, v) match {
    case (Nil, _) => v
    case (_, Nil) => u
    case (headU :: tailU, headV :: tailV) =>
      if (headU._2 <= headV._2) headU :: merge(tailU, v)
      else headV :: merge(u, tailV)
  }
  // Define the mergeSort function
  def mergeSortHelper(l: Gradebook): Gradebook = {
    val n = l.length / 2
    if (n == 0) l
    else {
      val (left, right) = l.splitAt(n)
      merge(mergeSortHelper(left), mergeSortHelper(right))
    }
  }

  mergeSortHelper(l)
}

println(mergeSort(gradebook))

// 3.3.5

def honorsList(g: Gradebook): List[Str] = {
  pass(mergeSort(g).reverse)
}

println(honorsList(gradebook))