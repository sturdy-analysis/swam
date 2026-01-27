package swam.binary.custom.dwarf

import scala.jdk.CollectionConverters._
import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

abstract class DwarfOperationExpr

/** opcode: 0x03 */
case class DW_OP_addr(addr: Int) extends DwarfOperationExpr
/** opcode: 0x11*/
case class DW_OP_consts(value: Int) extends DwarfOperationExpr
/** opcode: 0xed */
case class DW_OP_WASM_location(op1: Int, op2: Int) extends DwarfOperationExpr
/** opcode: 0x91 */
case class DW_OP_fbreg(offset: Int) extends DwarfOperationExpr


/**
 * Welcome to magic number paradise. We hope you enjoy your stay.
 */
object LocationExpressionParser {
  def parseLocationExpression(locExpr: DWARFLocationExpression, addressSize: Int): DwarfOperationExpr = {
    if (!addressSize.equals(4)) sys.error("only parsing for LocationExpressions for the Target WASM32 are supported.")
    //ASSUMES 32BIT/4BYTE ADDRESSES

    locExpr.getExpression.toList match {
      // 0x03 = DW_OP_addr followed by 4 bytes
      case 0x03 :: b0 :: b1 :: b2 :: b3 :: Nil =>
        val addr = (b0 & 0xff) | ((b1 & 0xff) << 8) | ((b2 & 0xff) << 16) | ((b3 & 0xff) << 24)
        DW_OP_addr(addr)
      case 0x11 :: rest =>
        val (intFrom_sleb128, remaining) = readSLEB128(rest)
        remaining match {
          // 0x9f == DW_OP_stack_value
          case 0x9f :: Nil => DW_OP_consts(intFrom_sleb128)
          case _ => sys.error("DW_OP_consts was not followed by DW_OP_stack_value")
        }
      case _ => sys.error("locExpr did not follow an expected format: " + locExpr)
    }
  }

  def readSLEB128(bytes: List[Byte]): (Int, List[Byte]) = {
    var result = 0
    var shift = 0
    var rest = bytes
    var done = false
    var lastByte = 0

    while (!done && rest.nonEmpty) {
      val b = rest.head & 0xff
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
}