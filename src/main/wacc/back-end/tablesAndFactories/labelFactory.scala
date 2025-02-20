package wacc

 // Label generator
  private var labelCounter = 0
  private def genLabel(prefix: String): IRLabel = {
    labelCounter += 1
    val labelName = s"${prefix}_$labelCounter"
    IRLabel(labelName)
  }
