case class Database(tables: List[Table]) {
  override def toString: String = tables.map(_.toString).mkString("\n")

  def create(tableName: String): Database = tables.exists(_.name == tableName) match {
    case false => Database(tables :+ Table(tableName, List.empty))
    case _ => this
  }

  def drop(tableName: String): Database = Database(tables.filterNot(_.name == tableName))

  def selectTables(tableNames: List[String]): Option[Database] = {
    val selectedTables = tableNames.flatMap(name => tables.find(_.name == name))
    if (selectedTables.length == tableNames.length) Some(Database(selectedTables))
    else None
  }

  def join(table1: String, c1: String, table2: String, c2: String): Option[Table] = {
    val optTableA = tables.find(_.name == table1)
    val optTableB = tables.find(_.name == table2)

    (optTableA, optTableB) match {
      case (Some(tableA), Some(tableB)) =>
        val newHeader = (tableA.header ++ tableB.header.filterNot(_ == c2)).distinct

        val mergedRows = for {
          rowA <- tableA.data
          rowB <- tableB.data if rowA(c1) == rowB(c2)
        } yield {
          val newRow = newHeader.map { col =>
            val valueA = rowA.getOrElse(col, "")
            val valueB = rowB.getOrElse(col, "")
            if (col == c1) valueA else if (col == c2) valueB else mergeValues(valueA, valueB)
          }
          newRow.mkString(",")
        }

        val rowsOnlyInA = tableA.data.filterNot(rowA =>
          tableB.data.exists(rowB => rowA(c1) == rowB(c2))
        ).map { rowA =>
          val newRow = newHeader.map(col => rowA.getOrElse(col, ""))
          newRow.mkString(",")
        }

        val rowsOnlyInB = tableB.data.filterNot(rowB =>
          tableA.data.exists(rowA => rowA(c1) == rowB(c2))
        ).map { rowB =>
          val newRow = newHeader.map { col =>
            if (col == c1) rowB.getOrElse(c2, "")
            else rowB.getOrElse(col, "")
          }
          newRow.mkString(",")
        }

        val combinedRows = mergedRows ++ rowsOnlyInA ++ rowsOnlyInB

        val tableAsString = newHeader.mkString(",") + "\n" + combinedRows.mkString("\n")

        Some(Table("JoinedTable", tableAsString))

      case (Some(tableA), None) => Some(tableA)

      case (None, Some(tableB)) => Some(tableB)

      case _ => None
    }
  }

  private def mergeValues(valueA: String, valueB: String): String = {
    if (valueA.isEmpty) valueB
    else if (valueB.isEmpty || valueA == valueB) valueA
    else s"$valueA;$valueB"
  }

  // Implement indexing here
  def apply(index: Int): Table = tables(index)
}
