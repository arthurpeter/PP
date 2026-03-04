import scala.language.implicitConversions
// 5.1

class Animal(name: String) {
  override def toString: String = name
}
case class Cat(name: String) extends Animal(name)
case class Dog(name: String) extends Animal(name)

// 5.1.1

class Carrier[+T <: Animal](val content: T)

// 5.1.2

val catCarrier: Carrier[Cat] = new Carrier[Cat](Cat("Felix"))
val animalCarrier: Carrier[Animal] = catCarrier
val dogCarrier: Carrier[Dog] = new Carrier[Dog](Dog("Merv"))

class Vet[-T <: Animal] {
  def treat(patient: T): String = {
    "Can treat " + patient.toString
  }
}

// 5.1.3

val generalVet: Vet[Animal] = new Vet[Animal]
val dogVet: Vet[Dog] = generalVet
generalVet.treat(Cat("Bob"))
val catVet: Vet[Cat] = new Vet[Cat]

// 5.1.4

enum Ord:
  case LT, EQ, GT

class Comparator[T <: Animal] {
  def compare(o1: T, o2: T): Ord = {
    if (o1.toString < o2.toString) Ord.LT
    else if (o1.toString == o2.toString) Ord.EQ
    else Ord.GT
  }
}

// 5.1.5

def detFirst(lst: List[Animal]): Animal = {
  val comparator = new Comparator[Animal]

  def compareAnimals(animal1: Animal, animal2: Animal): Animal = {
    val result = comparator.compare(animal1, animal2)
    result match {
      case Ord.LT => animal1
      case Ord.EQ => animal1 // or animal2, both are equal in terms of ordering
      case Ord.GT => animal2
    }
  }

  lst.reduceLeft(compareAnimals)
}

val animals = List(new Animal("Cat"), new Animal("Dog"), new Animal("Elephant"), new Cat("Mike"), new Dog("Abel"))
val firstAnimal = detFirst(animals)
println(firstAnimal)

// 5.1.6

def apply(g: List[Animal] => Animal)(lst: List[Animal]): Animal = {
  g(lst)
}

apply(detFirst)(animals)

// 5.2.1

trait BoolExpr

case object True extends BoolExpr
case object False extends BoolExpr
case class Symbol(s: String) extends BoolExpr
case class And(e1: BoolExpr, e2: BoolExpr) extends BoolExpr
case class Or(e1: BoolExpr, e2: BoolExpr) extends BoolExpr
case class Not(e: BoolExpr) extends BoolExpr

// 5.2.2
implicit def boolToExpr(b: Boolean): BoolExpr = if (b) True else False

//Exemplu
val expr = And(Not(Or(Symbol("x"), Symbol("y"))), And(true, Symbol("z")))

// 5.2.3
extension (e: BoolExpr) {
  def &&(other: BoolExpr): BoolExpr = And(e, other)
  def ||(other: BoolExpr): BoolExpr = Or(e, other)
  def unary_~ : BoolExpr = Not(e)
}

// 5.2.4
trait BoolExpr {
  def getVars: List[String]
}

case object True extends BoolExpr {
  def getVars: List[String] = Nil
}

case object False extends BoolExpr {
  def getVars: List[String] = Nil
}

case class Symbol(s: String) extends BoolExpr {
  def getVars: List[String] = List(s)
}

case class And(e1: BoolExpr, e2: BoolExpr) extends BoolExpr {
  def getVars: List[String] = e1.getVars ++ e2.getVars
}

case class Or(e1: BoolExpr, e2: BoolExpr) extends BoolExpr {
  def getVars: List[String] = e1.getVars ++ e2.getVars
}

case class Not(e: BoolExpr) extends BoolExpr {
  def getVars: List[String] = e.getVars
}

// 5.2.5
trait BoolExpr {
  def getVars: List[String]
  def eval(store: Map[String, Boolean]): Boolean
}

case object True extends BoolExpr {
  def getVars: List[String] = Nil
  def eval(store: Map[String, Boolean]): Boolean = true
}

case object False extends BoolExpr {
  def getVars: List[String] = Nil
  def eval(store: Map[String, Boolean]): Boolean = false
}

case class Symbol(s: String) extends BoolExpr {
  def getVars: List[String] = List(s)
  def eval(store: Map[String, Boolean]): Boolean = store.getOrElse(s, false)
}

case class And(e1: BoolExpr, e2: BoolExpr) extends BoolExpr {
  def getVars: List[String] = e1.getVars ++ e2.getVars
  def eval(store: Map[String, Boolean]): Boolean = e1.eval(store) && e2.eval(store)
}

case class Or(e1: BoolExpr, e2: BoolExpr) extends BoolExpr {
  def getVars: List[String] = e1.getVars ++ e2.getVars
  def eval(store: Map[String, Boolean]): Boolean = e1.eval(store) || e2.eval(store)
}

case class Not(e: BoolExpr) extends BoolExpr {
  def getVars: List[String] = e.getVars
  def eval(store: Map[String, Boolean]): Boolean = !e.eval(store)
}

// 5.2.6
class Solver(formula: BoolExpr) {
  type Store = Map[String, Boolean]

  def interpretations: List[Store] = {
    def generateInterpretations(vars: List[String]): List[Store] = vars match {
      case Nil => List(Map.empty[String, Boolean])
      case v :: tail =>
        val tailInterpretations = generateInterpretations(tail)
        tailInterpretations.flatMap { store =>
          List(store + (v -> true), store + (v -> false))
        }
    }

    val variables = formula.getVars
    generateInterpretations(variables)
  }

  def solve: Option[Store] = {
    val allInterpretations = interpretations
    allInterpretations.find { store =>
      formula.eval(store)
    }
  }
}