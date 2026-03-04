object Queries {

  def killJackSparrow(t: Table): Option[Table] = queryT((Some(t),"FILTER", Not(Field("name", _ == "Jack"))))

  def insertLinesThenSort(db: Database): Option[Table] = {
    val insertedTableDB = queryDB((Some(db), "CREATE", "Inserted Fellas"))

    val insertedValues = List(
      Map("name" -> "Ana", "age" -> "93", "CNP" -> "455550555"),
      Map("name" -> "Diana", "age" -> "33", "CNP" -> "255532142"),
      Map("name" -> "Tatiana", "age" -> "55", "CNP" -> "655532132"),
      Map("name" -> "Rosmaria", "age" -> "12", "CNP" -> "855532172")
    )

    val selectedTable = queryDB((insertedTableDB, "SELECT", List("Inserted Fellas"))).get.tables.head

    val finishedTable = queryT((Some(selectedTable), "INSERT", insertedValues))

    val sortedTable = queryT((finishedTable, "SORT", "age"))

    sortedTable
  }

  def youngAdultHobbiesJ(db: Database): Option[Table] = {
    val joinedTable = queryDB((Some(db), "JOIN", "People", "name", "Hobbies", "name")).get.tables.head

    val filteredTable = queryT((Some(joinedTable), "FILTER", And(
      Field("age", _ < "25"),
      And(Field("name", _.startsWith("J")),
      Not(Field("hobby", _.isEmpty)))
    )))

    val extractedColumns = queryT((filteredTable, "EXTRACT", List("name", "hobby")))

    extractedColumns
  }
}
