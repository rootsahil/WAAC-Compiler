package wacc

// Label generator
object LabelGenerator {
  private var labelCounter = COUNT_INIT
  def genLabel(prefix: String): IRLabel = {
    labelCounter += 1
    val labelName = s"${prefix}_$labelCounter"
    IRLabel(labelName)
  }
  def genGenericLabel(): Label = {
    val labelName = s".L$labelCounter"
    labelCounter += 1
    Label(labelName)
  }
  def convertLabel(irLabel: IRLabel): Label = Label(irLabel.label)
}
