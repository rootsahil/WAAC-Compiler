package wacc

//This function will identify the leaders in a list of IR instructions and return the line#s
def identifyLeaders(ir: List[IRInstr]): Set[Int] = {

    val leaders = scala.collection.mutable.Set[Int]()

    //according to dragon book: the first TAC is a leader, so add line 0 to the leaders set
    if (ir.nonEmpty) {
        leaders += 0
    }

    for ((instr, lineNo) <- ir.zipWithIndex) {
        instr match {
            // any instruction that is the target of a conditional or uncoditional jump is a leader
            case IRLabelDef(IRLabel(lbl)) => 
                leaders += lineNo 
            
            // instruction after a jump is a leader ?
            case IRJump(IRLabel(lbl)) =>
                leaders += lineNo + 1
            
            // instruction after a conditional jump is a leader ?

            case IRJumpTrue(_, IRLabel(lbl)) =>
                leaders += lineNo + 1

            //the 'classical solution' treats this as a single instruction in the block
            case IRCall(_, IRLabel(lbl)) =>
                leaders += lineNo + 1
            
            case IRReturn(_) =>
                if (lineNo + 1 < ir.length) {
                    leaders += (lineNo + 1)
                }
                
            case _ => 
        }
    }
    leaders.toSet
}
