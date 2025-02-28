package wacc

import SpecialReg.*
import LoadOrStore.*
import ErrorHelper._

object ArraysHelper {

  val arrayStore4Label = Label("_arrayStore4")
  val arrayLoad4Label = Label("_arrayLoad4")
  val arrayStore8Label = Label("_arrayStore8")
  val arrayLoad8Label = Label("_arrayLoad8")
  val arrayStore1Label = Label("_arrayStore1")
  val arrayLoad1Label = Label("_arrayLoad1")

  // Array ptr in X7, index in X17, value in X8, address in X18
  def arrayAccessIndex(byteSize: Int): (List[AsmInstr]) = {
    val indexReg = arrayIndexRegW
    val tempReg = tempRegExprW
    List(
      // Save LR and XZR on stack
      STP(LR, XZR, SP, Some(STACK_SIXTEEN_IMMEDIATE), Some(OfsMode.PreIndex)),
      // Check index < 0
      CMP(indexReg, Imm(LOWER_BOUND_FOR_ARRAY_INDEX)),
      CSEL(outOfBoundsOutputReg, arrayIndexRegX, outOfBoundsOutputReg, CF.LT),
      BLT(outOfBoundsLabel),
      // Load array length to tempReg, if index > length then out of bounds error
      LDUR(
        tempReg,
        arrayReg,
        Some(Imm(-BYTES_PER_ARRAY_ELEMENT)),
        Some(OfsMode.SignedOffset)
      ),
      // Check index >= length
      CMP(indexReg, tempReg),
      CSEL(outOfBoundsOutputReg, arrayIndexRegX, outOfBoundsOutputReg, CF.GE),
      BGE(outOfBoundsLabel)
    )
  }

  // load: pass false, store: pass true; byteSize: 1, 4, or 8
  def arrayLoadOrStore(
      loadOrStore: LoadOrStore,
      byteSize: Int
  ): (List[AsmInstr], FuncDefs) = {

    // Determine label for load/store based on mode and byte size
    val labelDef = loadOrStore match {
      case STORE_MODE =>
        byteSize match {
          case ONE_BYTE => arrayStore1Label
          case FOUR_BYTES => arrayStore4Label
          case EIGHT_BYTES => arrayStore8Label
        }
      case LOAD_MODE =>
        byteSize match {
          case ONE_BYTE => arrayLoad1Label
          case FOUR_BYTES => arrayLoad4Label
          case EIGHT_BYTES => arrayLoad8Label
        }
    }

    // Shift amount based on byte size
    val shiftAmount: Int = byteSize match {
      case BYTES_PER_ARRAY_ELEMENT => SHIFT_TWO
      case BYTES_PER_POINTER       => SHIFT_THREE
      case _                       => SHIFT_ZERO
    }

    // Instructions for load or store
    val instr = byteSize match {
      case 1 =>
        loadOrStore match {
          case STORE_MODE => List(STRB_WITH_SHIFT(arrayValRegW, arrayReg, arrayIndexRegX))
          case LOAD_MODE  => List(LDRB_WITH_SHIFT(arrayRegW, arrayReg, arrayIndexRegX))
        }
      case 4 =>
        loadOrStore match {
          case STORE_MODE =>
            List(STR_WITH_SHIFT(arrayValRegW, arrayReg, arrayIndexRegX, Imm(shiftAmount)))
          case LOAD_MODE =>
            List(LDR_WITH_SHIFT(arrayRegW, arrayReg, arrayIndexRegX, Imm(shiftAmount)))
        }
      case 8 =>
        loadOrStore match {
          case STORE_MODE =>
            List(
              STR_WITH_SHIFT(arrayValReg, arrayReg, arrayIndexRegX, Imm(shiftAmount))
            )
          case LOAD_MODE =>
            List(LDR_WITH_SHIFT(arrayReg, arrayReg, arrayIndexRegX, Imm(shiftAmount)))
        }
    }
    val label = List(LabelDef(labelDef))
    val accessInstr = arrayAccessIndex(byteSize)

    // Handle out of bounds checks
    val (outOfBounds, funcs) = outOfBoundsInstr()
    val funcUsed = List((outOfBoundsLabel, outOfBounds))

    (label ++ accessInstr ++ instr ++ restoreLRRet, funcUsed ++ funcs)
  }

  def arrayAllocHelper(
      dest: IRTemp,
      size: Int,
      totalSize: Int,
      table: TempVarTable
  ): (List[AsmInstr], FuncDefs) = {
    val tempReg1 = tempRegPtr
    val tempReg2 = arrayValRegW
    val allocateInstr = List(
      MOV(mallocReturnReg, Imm(totalSize)),
      BL(mallocLabel),
      MOV(tempReg1, mallocReturnReg),
      // Adjust pointer to first array elemen
      ASM_ADD(tempReg1, tempReg1, Imm(BYTES_PER_ARRAY_ELEMENT)),
      // Store array size = 0 at offset -4
      MOV(tempReg2, Imm(size)),
      STUR(tempReg2, tempReg1, Imm(-BYTES_PER_ARRAY_ELEMENT))
    )
    val (malloc, funcs) = mallocInstr()
    val funcUsed = List((mallocLabel, malloc))
    (
      allocateInstr ++ storeHelper(tempReg1, table.getOffsetFromTemp(dest)),
      funcUsed ++ funcs
    )
  }
}
