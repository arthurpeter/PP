import scala.annotation.tailrec

object Regression {

  def regression(dataset_file: String,
                attribute_columns: List[String],
                value_column: String,
                test_percentage: Double,
                alpha: Double,
                gradient_descent_steps: Int): (Matrix, Double) = {
    val dataset = Dataset(dataset_file)

    val selectedDataset = dataset.selectColumns(attribute_columns :+ value_column)

    val (trainData, testData) = selectedDataset.split(test_percentage)

    val trainX = Matrix(trainData.selectColumns(attribute_columns)).++(1.0)

    val trainY = Matrix(trainData.selectColumn(value_column))

    val W = Matrix(List.fill(trainX.width.get)(List(0.0)))

    @tailrec
    def gradientDescent(currentStep: Int, W: Matrix): Matrix = {
      if (currentStep <= gradient_descent_steps) {
        val predictions = trainX * W
        val error = predictions - trainY
        val gradient = trainX.transpose * error
        val updateGradient = gradient.map(_ * alpha / trainX.height.get.toDouble)
        val updatedW = W - updateGradient
        gradientDescent(currentStep + 1, updatedW)
      } else {
        W
      }
    }

    val finalW = gradientDescent(1, W)

    val testX = Matrix(testData.selectColumns(attribute_columns)).++(1.0)

    val testY = Matrix(testData.selectColumn(value_column))

    val testPredictions = testX * finalW
    
    val errors = (testY - testPredictions).map(Math.abs).data.get
    val sum = errors.foldLeft(0.0)((acc, row) =>
      acc + row.foldLeft(0.0)((acc, elem) =>
        acc + elem))
    val error = sum / testY.height.get
    
    (finalW, error)
  }

  def main(args: Array[String]): Unit = {
    // Exemplu de utilizare
    print(regression("datasets/houseds.csv", List("GrLivArea", "YearBuilt"), "SalePrice", 0.1, 1e-7, 10000))
  }
}