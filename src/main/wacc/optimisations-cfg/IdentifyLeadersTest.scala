// package wacc

// object IdentifyLeadersTest {
//   def main(args: Array[String]): Unit = {
//     // Test case: IR instructions with function calls, returns, and jumps
//     val testIR: List[IRInstr] = List(
//       IRCall(IRTemp(1), IRLabel("foo")),       // (1) Function call
//       IRAssign(IRTemp(2), IRInt(10)),          // (2) Normal instruction
//       IRLabelDef(IRLabel("foo")),              // (3) Function label (should be leader)
//       IRAssign(IRTemp(3), IRInt(20)),          // (4) Function body
//       IRReturn(IRTemp(3)),                     // (5) Function return (should be leader)
//       IRAssign(IRTemp(4), IRInt(30))           // (6) Instruction after function call (should be leader)
//     )

//     // Call the function to identify leaders
//     val leaders = identifyLeaders(testIR)

//     // Print the leaders
//     println("Identified Leaders: " + leaders.mkString(", "))
//   }
// }
