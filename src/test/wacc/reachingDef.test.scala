package wacc.optimisations

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers.*
import wacc._

class ReachingDefinitionsSpec extends AnyFlatSpec {

  "computeGenKill" should "correctly compute GEN and KILL sets for loop example" in {
    // Define Basic Blocks
    val bb1 = BasicBlock(1, List(
      IRAssign(IRTemp(1),IRInt(1)), 
      IRAssign(IRTemp(2),IRInt(2)), 
      IRAssign(IRTemp(3),IRInt(0)),
      IRJump(IRLabel("while_cond_1"))
    ))
    
    val bb2 = BasicBlock(2, List(
      IRAssign(IRTemp(5),IRBinOp(IROp.Add,IRTemp(1),IRTemp(2))), 
      IRAssign(IRTemp(6),IRTemp(5)),
      IRAssign(IRTemp(7),IRBinOp(IROp.Add,IRTemp(3),IRInt(1))), 
      IRAssign(IRTemp(3),IRTemp(7))
    ))
    
    val bb3 = BasicBlock(3, List(
      IRAssign(IRTemp(4),IRBinOp(IROp.Lt,IRTemp(3),IRInt(3))), 
      IRJumpTrue(IRTemp(4),IRLabel("while_body_2"))
    ))

    // Define CFG
    val cfg = ControlFlowGraph(
      entryNode = 1,
      exitNode = 3,
      nodes = List(bb1, bb2, bb3).map(bb => CFGNode(bb.id, bb)),
      edges = List(
        CFGEdge(1, 3, None),  // Jump from BB1 -> BB3
        CFGEdge(3, 2, Some("True")), // If condition true, jump to BB2
        CFGEdge(2, 3, None)   // Loop back to BB3
      )
    )

    // Compute GEN and KILL
    val genKill = computeGenKill(cfg)

    println("\n==== GEN and KILL Sets ====")
    genKill.foreach { case (bb, data) =>
    println(s"Basic Block: BB$bb")
    println(s"  GEN: ${data.genSet.map(d => s"(${d.basicBlockid}, ${d.variable})")}")
    println(s"  KILL: ${data.killSet.map(k => k.toString)}\n")
  }
  }

  "computeReachingDefinitions" should "correctly propagate definitions in loop example" in {
    // Define Basic Blocks (same as before)
   val bb1 = BasicBlock(1, List(
      IRAssign(IRTemp(1),IRInt(1)), 
      IRAssign(IRTemp(2),IRInt(2)), 
      IRAssign(IRTemp(3),IRInt(0)),
      IRJump(IRLabel("while_cond_1"))
    ))
    
    val bb2 = BasicBlock(2, List(
      IRAssign(IRTemp(5),IRBinOp(IROp.Add,IRTemp(1),IRTemp(2))), 
      IRAssign(IRTemp(6),IRTemp(5)),
      IRAssign(IRTemp(7),IRBinOp(IROp.Add,IRTemp(3),IRInt(1))), 
      IRAssign(IRTemp(3),IRTemp(7))
    ))
    
    val bb3 = BasicBlock(3, List(
      IRAssign(IRTemp(4),IRBinOp(IROp.Lt,IRTemp(3),IRInt(3))), 
      IRJumpTrue(IRTemp(4),IRLabel("while_body_2"))
    ))

    // Define CFG
    val cfg = ControlFlowGraph(
      entryNode = 1,
      exitNode = 3,
      nodes = List(bb1, bb2, bb3).map(bb => CFGNode(bb.id, bb)),
      edges = List(
        CFGEdge(1, 3, None),  // Jump from BB1 -> BB3
        CFGEdge(3, 2, Some("True")), // If condition true, jump to BB2
        CFGEdge(2, 3, None)   // Loop back to BB3
      )
    )

    // Compute GEN and KILL
    val genKill = computeGenKill(cfg)

    // Compute Reaching Definitions
    val reachingDefs = computeReachingDefinitions(cfg, genKill)

    println("\n==== ReachIn and ReachOut Sets ====")
    reachingDefs.foreach { case (bb, data) =>
    println(s"Basic Block: BB$bb")
    println(s"  ReachIn: ${data.reachIn.map(d => s"(${d.basicBlockid}, ${d.variable})")}")
    println(s"  ReachOut: ${data.reachOut.map(d => s"(${d.basicBlockid}, ${d.variable})")}\n")
}

  }
}
