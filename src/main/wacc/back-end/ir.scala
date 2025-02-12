package wacc

sealed trait Operand 

case class IRInt(value: BigInt)            extends Operand
case class IRBool(value: Boolean)          extends Operand
case class IRChar(value: Char)             extends Operand
case class IRString(value: String)         extends Operand
case class IRVar(qn: QualifiedName)        extends Operand  
case class IRTemp(id: Int)                 extends Operand  

sealed trait IRInstr

case class IRAssign(dst: Operand, src: Operand) extends IRInstr

case class IRMul(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRDiv(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRMod(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRAdd(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRSub(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRGt(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRGte(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRLt(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRLte(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IREq(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRNeq(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IRAnd(dst: Operand, left: Operand, right: Operand) extends IRInstr
case class IROr(dst: Operand, left: Operand, right: Operand) extends IRInstr

case class IRNot(dst: Operand, src: Operand) extends IRInstr
case class IRNeg(dst: Operand, src: Operand) extends IRInstr
case class IRLen(dst: Operand, src: Operand) extends IRInstr
case class IROrd(dst: Operand, src: Operand) extends IRInstr
case class IRChr(dst: Operand, src: Operand) extends IRInstr

case class IRLabel(label: String) extends IRInstr

case class IRJump(label: IRLabel) extends IRInstr

case class IRJumpZero(label: IRLabel) extends IRInstr

case class IRExit(code: Operand) extends IRInstr

case class IRFuncDef(name: String, 
                    params: List[IRVar], body: List[IRInstr]) extends IRInstr

case class IRCall(dst: Operand, name: String, args: List[Operand]) extends IRInstr

case class IRReturn(value: Operand) extends IRInstr

case class IRParam(param: Operand) extends IRInstr 

case class IRPrint(value: Operand) extends IRInstr

case class IRRead(dst: Operand) extends IRInstr





// begin
// int d = 3;
// if d == 3 then
//   exit 4
//   else
//     exit 5
//     fi;
// int x = 5
// end
// [
// IRAssign(IRTemp(1), 3)           ir symbol table: 1 <-> qn0,
// IRLabel("")
// IRCmp(IRTemp(1), IRInt(3))
// IRJumpZero(IRLabel(1, [IRExit(IRInt(4))]))
// IRExit(IRInt(5))
// ]

// mov r1 #3
// cmp r1 #3
// j.z l1
// mov r0 #5
// call.exit
// j l2

// l1:
//   mov r0 #4
//   call.exit

// l2:

