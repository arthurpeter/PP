class Dataset(m: List[List[String]]) {
  val data: List[List[String]] = m
  override def toString: String = {
    data.map(_.mkString(",")).mkString("\n")
  }

  def selectColumn(col: String): Dataset = {
    val columnIndex = getHeader.indexOf(col)
    val selectedData = data.map(row => List(row(columnIndex)))
    new Dataset(selectedData)
  }

  def selectColumns(cols: List[String]): Dataset = {
    val columnIndices = cols.foldRight(List[Int]()) ((col, acc) =>
      getHeader.indexOf(col) :: acc
    )

    val selectedData = data.map(row => columnIndices.map(index => row(index)))
    new Dataset(selectedData)
  }

  def split(percentage: Double): (Dataset, Dataset) = {
    val sortedBody = data.tail.sortBy(row => row.head)

    val splitIndex = math.ceil(1 / percentage).toInt

    val (testDataIndexed, trainDataIndexed) = sortedBody.zipWithIndex.partition((_, index) =>
      index % splitIndex == splitIndex - 1)

    // Reattach header to split datasets
    val trainDataset = new Dataset(data.head :: trainDataIndexed.map(_._1))
    val testDataset = new Dataset(data.head :: testDataIndexed.map(_._1))

    (trainDataset, testDataset)
  }

  def size: Int = data.size
  def getRows: List[List[String]] = data
  def getHeader: List[String] = data.head
}

object Dataset {
  def apply(csv_filename: String): Dataset = {
    val fileContent = scala.io.Source.fromFile(csv_filename).getLines().toList
    val data = fileContent.map(_.split(",").toList)
    new Dataset(data)
  }
  def apply(ds: List[List[String]]): Dataset = new Dataset(ds)
}
