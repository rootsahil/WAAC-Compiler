// package reachingDefTest

// import org.scalatest.flatspec.AnyFlatSpec
// import org.scalatest.matchers.should.Matchers.*
// import wacc._

// class ReachingDefinitionsSpec extends AnyFlatSpec {
//     // int a = 1;
//     // int b = 2;
//     // int i = 0;
//     // while i < 3 do 
//     // int c = a + b;
//     // i =  i + 1
//     // done
//     val ir = List(
//       IRAssign(IRTemp(1),IRInt(1)), 
//       IRAssign(IRTemp(2),IRInt(2)), 
//       IRAssign(IRTemp(3),IRInt(0)), 
//       IRJump(IRLabel("while_cond_1")), 
//       IRLabelDef(IRLabel("while_body_2")), 
//       IRAssign(IRTemp(5),IRBinOp(IROp.Add,IRTemp(1),IRTemp(2))), 
//       IRAssign(IRTemp(6),IRTemp(5)), 
//       IRAssign(IRTemp(7),IRBinOp(IROp.Add,IRTemp(3),IRInt(1))), 
//       IRAssign(IRTemp(3),IRTemp(7)), 
//       IRLabelDef(IRLabel("while_cond_1")), 
//       IRAssign(IRTemp(4),IRBinOp(IROp.Lt,IRTemp(3),IRInt(3))), 
//       IRJumpTrue(IRTemp(4),IRLabel("while_body_2")))
//     controlFlowAnalysis(ir)
// }

