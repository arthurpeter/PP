type Mat = List[List[Double]]

class Matrix(m: Option[List[List[Double]]]) {

  def transpose: Matrix = {
    val transposedData = m.map(matrix => {
      val numRows = matrix.length
      val numCols = width.get
      (0 until numCols).foldLeft(List.fill(numCols)(List.empty[Double]))((acc, colIdx) =>
        (0 until numRows).foldLeft(acc)((accInner, rowIdx) =>
          accInner.updated(colIdx, accInner(colIdx) :+ matrix(rowIdx)(colIdx))))
    })
    new Matrix(transposedData)
  }

  def map(f: Double => Double): Matrix = {
    val mappedData = m match {
      case Some(matrix) =>
        val mappedRows = matrix.foldRight(List.empty[List[Double]])((row, acc) =>
          row.foldRight(List.empty[Double])((elem, rowAcc) =>
            f(elem) :: rowAcc ):: acc)
        Some(mappedRows)
      case None => None
    }
    new Matrix(mappedData)
  }

  def *(other: Matrix): Matrix = (m, other.data) match {
    case (Some(data1), Some(data2)) if data1.nonEmpty && data2.nonEmpty &&
      data1.head.size == data2.size =>
      val resultData = data1.map(rowA =>
      data2.transpose.map(colB =>
      (rowA zip colB).map((a,b) => a * b).sum))
      new Matrix(Some(resultData))
    case _ => new Matrix(None)
  }

  def ++(x: Double): Matrix = m match {
    case Some(data) =>
      val result = data.map(row => row :+ x)
      new Matrix(Some(result))
    case None => new Matrix(None)
  }

  def -(other: Matrix): Matrix = (m, other.data) match {
    case (Some(data1), Some(data2)) if data1.size == data2.size &&
      data1.head.size == data2.head.size =>
      val resultData = (data1 zip data2).map((row1, row2) =>
        (row1 zip row2).map((a, b) => a - b ))
      new Matrix(Some(resultData))
    case _ => new Matrix(None)
  }

  def data: Option[Mat] = m
  def height: Option[Int] = m.map(_.size)
  def width: Option[Int] = m.flatMap(_.headOption.map(_.size))
  override def toString: String = m.map(_.map(_.mkString(",")).mkString("\n")).getOrElse("Matrix(None)")
}

object Matrix {
  def apply(data: Mat): Matrix = new Matrix(Some(data))

  def apply(data: Option[Mat]): Matrix = new Matrix(data)

  def apply(dataset: Dataset): Matrix = {
    val filteredData = dataset.getRows.tail.map(_.map(_.toDouble))
    new Matrix(Some(filteredData))
  }
}
