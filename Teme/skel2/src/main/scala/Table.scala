type Row = Map[String, String]
type Tabular = List[Row]

case class Table (tableName: String, tableData: Tabular) {

  override def toString: String =
    header.mkString(",") + "\n" + data.map(_.values.mkString(",")).mkString("\n")

  def insert(row: Row): Table = tableData.contains(row) match {
    case true => Table(tableName, tableData)
    case _ => Table(tableName, tableData :+ row)
  }

  def delete(row: Row): Table = Table(tableName, tableData.filterNot(_ == row))

  def sort(column: String): Table = Table(tableName, tableData.sortBy(_.getOrElse(column, "")))

  def update(f: FilterCond, updates: Map[String, String]): Table = {
    val updatedData = tableData.map { row =>
      f.eval(row) match {
        case Some(true) => row ++ updates
        case _ => row
      }
    }
    Table(tableName, updatedData)
  }

  def filter(f: FilterCond): Table = Table(tableName, tableData.filter(f.eval(_).getOrElse(false)))

  def select(columns: List[String]): Table = Table(tableName, tableData.map(_.view.filterKeys(columns.contains).toMap))

  def header: List[String] = tableData.head.keys.toList
  def data: Tabular = tableData
  def name: String = tableName
}

object Table {
  def apply(name: String, s: String): Table = {
    val rows = s.split("\n").map(_.split(",", -1).toList)
    val header = rows.headOption.getOrElse(List.empty)
    val data = rows.tail.map(row => header.zip(row).toMap)
    Table(name, data.toList)
  }
}

extension (table: Table) {
  def apply(index: Int): Option[Row] = table.tableData.lift(index)
  def apply(columnName: String): Int = {
    table.header.zipWithIndex.find { case (col, _) =>
      col == columnName
    }.map(_._2).getOrElse(-1)
  }
}
