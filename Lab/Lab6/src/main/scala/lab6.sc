// 6.1.1

implicit class StringOps(val s: String) {
  def <<(n: Int): String = {
    val shift = n % s.length
    s.substring(shift)
  }

  def >>(n: Int): String = {
    val shift = s.length - (n % s.length)
    s.substring(0, shift)
  }

  def <<<(n: Int): String = {
    val shift = n % s.length
    s.substring(shift) + s.substring(0, shift)
  }

  def >>>(n: Int): String = {
    val shift = s.length - (n % s.length)
    s.substring(shift) + s.substring(0, shift)
  }

  def -(remove: String): String = {
    s.replace(remove, "")
  }

  def unary_~ : String = {
    s.map {
      case c if c.isLower => c.toUpper
      case c if c.isUpper => c.toLower
      case c => c
    }
  }

  def <=>(other: String): Int = {
    val comparison = s.compare(other)
    if (comparison < 0) -1
    else if (comparison > 0) 1
    else 0
  }

  def /(chunkSize: Int): List[String] = {
    s.grouped(chunkSize).toList
  }
}

val result1 = "odersky" << 2

val result2 = "odersky" >> 2

//6.1.2

val result3 = "odersky" >>> 2

val result4 = "odersky" <<< 2

// 6.1.3

val result = "Implement the ''-'' operator between two strings that removes occurrences of the second string from the first one:" - "th"

// 6.1.4

val result = ~"xXx1337ScAlAcOdErxXx"

// 6.1.5

val res1 = "haskell" <=> "java"
val res2 = "scala" <=> "java"
val res3 = "scala" <=> "scala"

// 6.1.6

val res9 = "scalable language" / 3

// 6.2
trait Player {}

case object One extends Player {
  override def toString: String = "X"
}

case object Two extends Player {
  override def toString: String = "0"
}

case object Empty extends Player {
  override def toString: String = "."
}

type Line = List[Player]
type BoardList = List[Line]

// 6.2.4
case class Board(b: BoardList) {
  override def toString: String = b.map(_.mkString).reduce(_ + "\n" + _)

  // 6.2.5
  def getColumns: Board = {
    val transposedBoardList: BoardList = b.transpose
    Board(transposedBoardList)
  }

  // 6.2.6
  def getFstDiag: Line = {
    (for (i <- b.indices) yield b(i)(i)).toList
  }

  def getSndDiag: Line = {
    (for (i <- b.indices) yield b(i)(b.length - 1 - i)).toList
  }

  // 6.2.7
  def getAboveFstDiag: List[Line] = {
    (for (i <- b.indices; j <- 0 until i) yield b(i)(j)).grouped(b.length - 1).toList.map(_.toList)
  }

  def getBelowFstDiag: List[Line] = {
    (for (i <- b.indices; j <- (i + 1) until b.length) yield b(i)(j)).grouped(b.length - 1).toList.map(_.toList)
  }


  def getAboveSndDiag: List[Line] = {
    (for (i <- b.indices; j <- 0 until (b.length - 1 - i)) yield b(i)(j)).grouped(b.length - 1).toList.map(_.toList)
  }

  def getBelowSndDiag: List[Line] = {
    (for (i <- b.indices; j <- (b.length - i) until b.length) yield b(i)(j)).grouped(b.length - 1).toList.map(_.toList)
  }

  // 6.2.8
  def winner(p: Player): Boolean = {
    // Verifica randurile
    val rowWinner = b.exists(row => row.forall(_ == p))

    // Verifica coloanele
    val colWinner = b.transpose.exists(col => col.forall(_ == p))

    // Verifica diagonalele
    val fstDiagWinner = getFstDiag.forall(_ == p)
    val sndDiagWinner = getSndDiag.forall(_ == p)

    rowWinner || colWinner || fstDiagWinner || sndDiagWinner
  }

}

// 6.2.1
def makeBoard(s: String): Board = {
  def toPos(c: Char): Player =
    c match {
      case 'X' => One
      case '0' => Two
      case _ => Empty
    }

  val boardList: BoardList = s.split('\n').map(_.map(toPos).toList).toList
  Board(boardList)
}

// 6.2.2
def isFree(board: Board, x: Int, y: Int): Boolean = {
  if (x >= 0 && x < board.b.length && y >= 0 && y < board.b.length) {
    board.b(x)(y) == Empty
  } else {
    false
  }
}

val boardString =
  ".X...X.\n" +
    "...0...\n" +
    "...0...\n" +
    ".X.0..X\n" +
    "0..0..0\n" +
    "...0...\n" +
    "...X..."

val board = makeBoard(boardString)

println(isFree(board, 1, 2))
println(isFree(board, 0, 1))

// 6.2.3
def complement(p: Player): Player = p match {
  case One => Two
  case Two => One
  case Empty => Empty
}
println(complement(One))
println(complement(Two))
println(complement(Empty))

// 6.2.4
val boardString =
  ".X...X.\n" +
    "...0...\n" +
    "...0...\n" +
    ".X.0..X\n" +
    "0..0..0\n" +
    "...0...\n" +
    "...X..."
val board = makeBoard(boardString)

// 6.2.5
println(board.getColumns)

// 6.2.6
println(board.getFstDiag)
println(board.getSndDiag)

// 6.2.7
println(board.getAboveFstDiag)
println(board.getBelowFstDiag)
println(board.getAboveSndDiag)
println(board.getBelowSndDiag)

// 6.2.8
println(board.winner(One))
println(board.winner(Two))

// 6.2.9

def update(p: Player)(ln: Int, col: Int): Board = {
  def updateLine(player: Player)(line: Line, index: Int): Line = {
    if (index == col) player :: line.tail
    else line.head :: updateLine(player)(line.tail, index + 1)
  }

  def updateBoard(board: BoardList, index: Int): BoardList = {
    if (index == ln) updateLine(p)(board.head, 0) :: board.tail
    else board.head :: updateBoard(board.tail, index + 1)
  }

  Board(updateBoard(board.b, 0))
}

// 6.2.10

def next(p: Player): List[Board] = {
  def nextMove(row: Int, col: Int, board: Board): List[Board] = {
    if (row >= board.b.length) Nil
    else if (col >= board.b(row).length) nextMove(row + 1, 0, board)
    else if (isFree(board, row, col)) {
      val updatedBoard = update(p)(row, col)
      updatedBoard :: nextMove(row, col + 1, updatedBoard)
    } else nextMove(row, col + 1, board)
  }

  nextMove(0, 0, board)
}

val t1 =
  """X0X0X0
    |0X0X0X
    |X0X0X0
    |.XX0..
    |X00...
    |X0X0X0""".stripMargin

val t2 =
  """......
    |......
    |......
    |.XX...
    |.0000.
    |......""".stripMargin

val t3 =
  """0X0X0.
    |000.X0
    |0.0X..
    |0..0..
    |0X..0X
    |...X..""".stripMargin

// Convert string representations to Board instances
val board1 = makeBoard(t1)
val board2 = makeBoard(t2)
val board3 = makeBoard(t3)

// Test the functions with the board instances
println(next(One)) // Generate next moves for player One
println(next(Two)) // Generate next moves for player Two