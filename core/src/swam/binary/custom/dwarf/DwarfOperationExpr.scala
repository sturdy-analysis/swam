package swam.binary.custom.dwarf

import swam.binary.custom.dwarf

import scala.jdk.OptionConverters.RichOptional
import swam.binary.custom.dwarf.llvm.{DWARFAddressRange, DWARFLocationExpression}

import scala.collection.mutable

final case class DwarfParseException(msg: String, bytes: List[Int] = Nil) extends RuntimeException(s"$msg: ${bytes.map(b => f"0x$b%02x").mkString(" ")}")

sealed trait DwarfOperationExpr

// ------------------------------
// Stack operations
// ------------------------------
/** 0x12 */
case object DW_OP_dup extends DwarfOperationExpr
/** 0x13 */
case object DW_OP_drop extends DwarfOperationExpr
/** 0x14 */
case object DW_OP_over extends DwarfOperationExpr
/** 0x15 */
case class DW_OP_pick(index: Int) extends DwarfOperationExpr // 1-byte stack index
/** 0x16 */
case object DW_OP_swap extends DwarfOperationExpr
/** 0x17 */
case object DW_OP_rot extends DwarfOperationExpr
/** 0x18 */
case object DW_OP_xderef extends DwarfOperationExpr
/** 0x9e */
case class DW_OP_implicit_value(bytes: List[Byte]) extends DwarfOperationExpr
/** 0x9f */
case object DW_OP_stack_value extends DwarfOperationExpr
/** 0x96 */
case object DW_OP_nop extends DwarfOperationExpr
/** 0x93 */
case class DW_OP_piece(size: Int) extends DwarfOperationExpr

// ------------------------------
// Arithmetic / logical operations
// ------------------------------
/** 0x19 */
case object DW_OP_abs extends DwarfOperationExpr
/** 0x1a */
case object DW_OP_and extends DwarfOperationExpr
/** 0x1b */
case object DW_OP_div extends DwarfOperationExpr
/** 0x1c */
case object DW_OP_minus extends DwarfOperationExpr
/** 0x1d */
case object DW_OP_mod extends DwarfOperationExpr
/** 0x1e */
case object DW_OP_mul extends DwarfOperationExpr
/** 0x1f */
case object DW_OP_neg extends DwarfOperationExpr
/** 0x20 */
case object DW_OP_not extends DwarfOperationExpr
/** 0x21 */
case object DW_OP_or extends DwarfOperationExpr
/** 0x22 */
case object DW_OP_plus extends DwarfOperationExpr
/** 0x23 */
case class DW_OP_plus_uconst(addend: Int) extends DwarfOperationExpr // ULEB128
/** 0x24 */
case object DW_OP_shl extends DwarfOperationExpr
/** 0x25 */
case object DW_OP_shr extends DwarfOperationExpr
/** 0x26 */
case object DW_OP_shra extends DwarfOperationExpr
/** 0x27 */
case object DW_OP_xor extends DwarfOperationExpr

// ------------------------------
// Comparison operations
// ------------------------------
/** 0x29 */
case object DW_OP_eq extends DwarfOperationExpr
/** 0x2a */
case object DW_OP_ge extends DwarfOperationExpr
/** 0x2b */
case object DW_OP_gt extends DwarfOperationExpr
/** 0x2c */
case object DW_OP_le extends DwarfOperationExpr
/** 0x2d */
case object DW_OP_lt extends DwarfOperationExpr
/** 0x2e */
case object DW_OP_ne extends DwarfOperationExpr

// ------------------------------
// Constants
// ------------------------------
/** 0x08 */
case class DW_OP_const1u(value: Int) extends DwarfOperationExpr
/** 0x09 */
case class DW_OP_const1s(value: Int) extends DwarfOperationExpr
/** 0x0a */
case class DW_OP_const2u(value: Int) extends DwarfOperationExpr
/** 0x0b */
case class DW_OP_const2s(value: Int) extends DwarfOperationExpr
/** 0x0c */
case class DW_OP_const4u(value: Int) extends DwarfOperationExpr
/** 0x0d */
case class DW_OP_const4s(value: Int) extends DwarfOperationExpr
/** 0x0e */
case class DW_OP_const8u(value: Long) extends DwarfOperationExpr
/** 0x0f */
case class DW_OP_const8s(value: Long) extends DwarfOperationExpr
/** 0x10 */
case class DW_OP_constu(value: Int) extends DwarfOperationExpr // ULEB128
/** 0x11 */
case class DW_OP_consts(value: Int) extends DwarfOperationExpr // SLEB128

// Opcode-encoded literals: DW_OP_lit0 .. DW_OP_lit31 (0x30..0x4f)
case class DW_OP_lit(value: Int) extends DwarfOperationExpr

// ------------------------------
// Registers
// ------------------------------
// DW_OP_reg0 .. DW_OP_reg31 (0x50..0x6f)
case class DW_OP_reg(reg: Int) extends DwarfOperationExpr
/** 0x90 */
case class DW_OP_regx(reg: Int) extends DwarfOperationExpr // ULEB128 register
// DW_OP_breg0 .. DW_OP_breg31 (0x70..0x8f)
case class DW_OP_breg(reg: Int, offset: Int) extends DwarfOperationExpr
/** 0x92 */
case class DW_OP_bregx(reg: Int, offset: Int) extends DwarfOperationExpr // ULEB128 reg + SLEB128 offset

// ------------------------------
// Memory/frame references
// ------------------------------
/** 0x03; needs to be changed if address size changes (currently 4 byte addresses in wasm32) */
case class DW_OP_addr(addr: Int /*depends on address size*/) extends DwarfOperationExpr
/** 0x91 */
case class DW_OP_fbreg(offset: Int) extends DwarfOperationExpr
/** 0x06 */
case object DW_OP_deref extends DwarfOperationExpr
/** 0x94 */
case class DW_OP_deref_size(size: Int) extends DwarfOperationExpr
/** 0x95 */
case class DW_OP_xderef_size(size: Int) extends DwarfOperationExpr

// ------------------------------
// Extensions (WASM, GNU, etc.)
// ------------------------------
/** 0xed */
case class DW_OP_WASM_location(kind: Int, index: Int) extends DwarfOperationExpr

case class DwarfOperationSequence(ops: List[DwarfOperationExpr], range: Option[DWARFAddressRange])

/**
 * Welcome to magic number paradise. We hope you enjoy your stay.
 */
object DwarfOperationExprParser {
  private object DwarfOpcodes {
    // Zero-operand opcodes
    val zeroOperand: Map[Int, DwarfOperationExpr] = Map(
      0x12 -> DW_OP_dup,
      0x13 -> DW_OP_drop,
      0x14 -> DW_OP_over,
    //0x15 is not zero operand
      0x16 -> DW_OP_swap,
      0x17 -> DW_OP_rot,
      0x18 -> DW_OP_xderef,
      0x19 -> DW_OP_abs,
      0x1a -> DW_OP_and,
      0x1b -> DW_OP_div,
      0x1c -> DW_OP_minus,
      0x1d -> DW_OP_mod,
      0x1e -> DW_OP_mul,
      0x1f -> DW_OP_neg,
      0x20 -> DW_OP_not,
      0x21 -> DW_OP_or,
      0x22 -> DW_OP_plus,
    //0x23 is not zero operand
      0x24 -> DW_OP_shl,
      0x25 -> DW_OP_shr,
      0x26 -> DW_OP_shra,
      0x27 -> DW_OP_xor,
      0x29 -> DW_OP_eq,
      0x2a -> DW_OP_ge,
      0x2b -> DW_OP_gt,
      0x2c -> DW_OP_le,
      0x2d -> DW_OP_lt,
      0x2e -> DW_OP_ne,
      0x9f -> DW_OP_stack_value,
      0x96 -> DW_OP_nop
    )

    // Single-operand ULEB128 opcodes
    val ulebOperand: Map[Int, Int => DwarfOperationExpr] = Map(
      0x10 -> DW_OP_constu.apply,
      0x23 -> DW_OP_plus_uconst.apply,
      0x90 -> DW_OP_regx.apply,
      0x93 -> DW_OP_piece.apply
    )

    // Single-operand SLEB128 opcodes
    val slebOperand: Map[Int, Int => DwarfOperationExpr] = Map(
      0x11 -> DW_OP_consts.apply,
      0x91 -> DW_OP_fbreg.apply
    )

    // Fixed-length operands
    val fixedUnaryOperand: Map[Int, List[Int] => DwarfOperationExpr] = Map(
      0x03 -> { bytes =>
        val addr = (bytes.head & 0xff) | ((bytes(1) & 0xff) << 8) | ((bytes(2) & 0xff) << 16) | ((bytes(3) & 0xff) << 24)
        DW_OP_addr(addr)
      }
    )

    // Ranges
    val litRange: Range = 0x30 to 0x4f
    val regRange: Range = 0x50 to 0x6f
    val bregRange: Range = 0x70 to 0x8f
  }
  def parseLocationExpression(locExpr: DWARFLocationExpression, addressSize: Int): DwarfOperationSequence = {
    if (!addressSize.equals(4)) throw DwarfParseException(s"only 4 byte addresses are supported at the moment")
    //ASSUMES 32BIT/4BYTE ADDRESSES

    //needs to be mapped to integers for safer pattern matching: (0xed would not match without this conversion because
    //scala converts them to an unsigned 0-255 ranged type instead of a signed -128-127 ranged type
    DwarfOperationSequence(parseBytes(locExpr.getExpression.toList.map(byte => byte & 0xFF)), locExpr.getPcRange.toScala)
  }

  private def parseBytes(bytes: List[Int]): List[DwarfOperationExpr] = bytes match {
    // base case: empty expression
    case Nil => Nil

    case opcode :: rest =>
      if (DwarfOpcodes.fixedUnaryOperand.contains(opcode)) {
        assert(rest.length >= 4, s"fixedUnaryOperands needs atleast 4 Bytes but only ${rest.length} were found")
        val op = DwarfOpcodes.fixedUnaryOperand(opcode)(rest.take(4))
        op :: parseBytes(rest.drop(4))
      } else if (DwarfOpcodes.slebOperand.contains(opcode)) {
        val (value, remaining) = readSLEB128(rest)
        DwarfOpcodes.slebOperand(opcode)(value) :: parseBytes(remaining)
      } else if (DwarfOpcodes.ulebOperand.contains(opcode)) {
        val (value, remaining) = readULEB128(rest)
        DwarfOpcodes.ulebOperand(opcode)(value) :: parseBytes(remaining)
      } else if (DwarfOpcodes.zeroOperand.contains(opcode)) {
        DwarfOpcodes.zeroOperand(opcode) :: parseBytes(rest)
      } else if (DwarfOpcodes.litRange.contains(opcode)) {
        DW_OP_lit(opcode - 0x30) :: parseBytes(rest)
      } else if (DwarfOpcodes.regRange.contains(opcode)) {
        DW_OP_reg(opcode - 0x50) :: parseBytes(rest)
      } else if (DwarfOpcodes.bregRange.contains(opcode)) {
        val (offset, remaining) = readSLEB128(rest)
        DW_OP_breg(opcode - 0x70, offset) :: parseBytes(remaining)
      } else if (opcode == 0x9e) { //DW_OP_implicit_value
        val (numBytes, remaining) = readULEB128(rest)
        DW_OP_implicit_value(remaining.take(numBytes).map(_.toByte)) :: parseBytes(remaining.drop(numBytes))
      }
      else if (opcode == 0xed) { //DW_OP_WASM_location
        val kind = rest.head
        if (kind == 3) { //indicates an u_int32 instead of an uleb128
          rest.tail match {
            case b0 :: b1 :: b2 :: b3 :: remaining =>
              val index = b0 + (b1 << 8) + (b2 << 16) + (b3 << 24)
              DW_OP_WASM_location(kind, index) :: parseBytes(remaining)
            case _ => sys.error(s"expected at least 4 bytes after DW_OP_WASM_location of kind 0x03 (global encoded as a 4 byte unsigned integer)")
          }
        } else {
          val (index, remaining) = readULEB128(rest.tail)
          DW_OP_WASM_location(kind, index) :: parseBytes(remaining)
        }
      } else {
        throw DwarfParseException(s"unknown DWARF opcode: ", bytes)
      }
  }

  def readSLEB128(bytes: List[Int]): (Int, List[Int]) = {
    var result = 0
    var shift = 0
    var rest = bytes
    var done = false
    var lastByte = 0

    while (!done && rest.nonEmpty) {
      val b = rest.head
      lastByte = b
      rest = rest.tail
      result |= (b & 0x7f) << shift
      shift += 7
      done = (b & 0x80) == 0
    }

    // Sign extend if the sign bit of the last byte read is set
    if ((shift < 32) && ((lastByte & 0x40) != 0)) {
      result |= -(1 << shift)
    }

    (result, rest)
  }
  //TODO: write a test for uleb128
  def readULEB128(bytes: List[Int]): (Int, List[Int]) = {
    var result = 0
    var shift = 0
    var rest = bytes
    var done = false
    var lastByte = 0

    while (!done && rest.nonEmpty) {
      val b = rest.head
      lastByte = b
      rest = rest.tail
      result |= (b & 0x7F) << shift  // take lower 7 bits and shift
      shift += 7
      done = (b & 0x80) == 0         // check continuation bit
    }
    (result, rest)  // return parsed value and remaining bytes
  }
}

/** defines what the result of the evaluation of a sequence can be */
sealed trait DwarfOperationSequenceResult
case class ByteMemoryAddr(addr: Int) extends DwarfOperationSequenceResult
case class ByteMemoryStackAddr(framebaseOffset: Int) extends DwarfOperationSequenceResult

sealed trait WasmLocation extends DwarfOperationSequenceResult
case class WasmGlobal(index: Int) extends WasmLocation
case class WasmFunctionLocal(index: Int) extends WasmLocation

case class placeholder() extends DwarfOperationSequenceResult

object DwarfOperationExprInterpreter {
  /** "temporary" helper functions to allow interpreting simple programs without a full interpreter */
  def interpAsFrameBaseOffset(dwarfStackProgram: DwarfOperationSequence): Option[DW_OP_fbreg] = {
    dwarfStackProgram.ops match {
      case DW_OP_fbreg(offset) :: Nil => Some(DW_OP_fbreg(offset))
      case _ => None
    }
  }

  def interpAsAddr(dwarfStackProgram: DwarfOperationSequence): Option[DW_OP_addr] = {
    dwarfStackProgram.ops match {
      case DW_OP_addr(addr) :: Nil => Some(DW_OP_addr(addr))
      case _ => None
    }
  }

  def interpAsWasmLocation(dwarfStackProgram: DwarfOperationSequence): Option[DW_OP_WASM_location] = {
    dwarfStackProgram.ops match {
      case DW_OP_WASM_location(kind, index) :: DW_OP_stack_value :: Nil => Some(DW_OP_WASM_location(kind, index))
      case _ => None
    }
  }

  def interp(dwarfStackProgram: DwarfOperationSequence): DwarfOperationSequenceResult = {
    println(s"[warning] using general purpose interp function for evaluating a DwarfOperationSequence. This interp function is currently not feature complete." +
      s"For simple DwarfOperationSequence instances use the provided interpAsAddr, interpAsFrameBaseOffset and interpAsWasmLocation functions")
    val stack = mutable.Stack[Int]()
    def performOperation(op: DwarfOperationExpr): Unit = {
      op match {
        case DW_OP_dup =>
          stack.push(stack.top)
        case DW_OP_drop =>
          stack.pop()
        case DW_OP_over =>
          val top = stack.pop
          val second = stack.top
          stack.push(top)
          stack.push(second)
        case DW_OP_pick(index) =>
          stack.push(stack(stack.size - 1 - index))
        case DW_OP_swap =>
          val a = stack.pop()
          val b = stack.pop()
          stack.push(a)
          stack.push(b)
        case DW_OP_rot =>
          val a = stack.pop()
          val b = stack.pop()
          val c = stack.pop()
          stack.push(b)
          stack.push(a)
          stack.push(c)
        case DW_OP_xderef => ???
        case DW_OP_implicit_value(bytes) => ???
        case DW_OP_stack_value => ???
        case DW_OP_nop => ???
        case DW_OP_piece(size) => ???
        case DW_OP_abs => ???
        case DW_OP_and => ???
        case DW_OP_div =>
          val b = stack.pop()
          val a = stack.pop()
          stack.push(a / b)
        case DW_OP_minus =>
          val b = stack.pop()
          val a = stack.pop()
          stack.push(a - b)
        case DW_OP_mod => ???
        case DW_OP_mul =>
          val b = stack.pop()
          val a = stack.pop()
          stack.push(a * b)
        case DW_OP_neg => ???
        case DW_OP_not => ???
        case DW_OP_or => ???
        case DW_OP_plus =>
          val b = stack.pop()
          val a = stack.pop()
          stack.push(a + b)
        case DW_OP_plus_uconst(addend) => ???
        case DW_OP_shl => ???
        case DW_OP_shr => ???
        case DW_OP_shra => ???
        case DW_OP_xor => ???
        case DW_OP_eq => ???
        case DW_OP_ge => ???
        case DW_OP_gt => ???
        case DW_OP_le => ???
        case DW_OP_lt => ???
        case DW_OP_ne => ???
        case DW_OP_const1u(value) => ???
        case DW_OP_const1s(value) => ???
        case DW_OP_const2u(value) => ???
        case DW_OP_const2s(value) => ???
        case DW_OP_const4u(value) => ???
        case DW_OP_const4s(value) => ???
        case DW_OP_const8u(value) => ???
        case DW_OP_const8s(value) => ???
        case DW_OP_constu(value) => ???
        case DW_OP_consts(value) => ???
        case DW_OP_lit(value) => ???
        case DW_OP_reg(reg) => ???
        case DW_OP_regx(reg) => ???
        case DW_OP_breg(reg, offset) => ???
        case DW_OP_bregx(reg, offset) => ???
        case DW_OP_addr(addr) => ???
        case DW_OP_fbreg(offset) => ???
        case DW_OP_deref => ???
        case DW_OP_deref_size(size) => ???
        case DW_OP_xderef_size(size) => ???
        case DW_OP_WASM_location(kind, index) => ???
      }
    }
    placeholder()
  }
}