package wacc  

def instrToString(instr: AsmInstr): String = instr match {
  case MOV(dest, src) => s"mov $dest $src"
  case _ => ""
}