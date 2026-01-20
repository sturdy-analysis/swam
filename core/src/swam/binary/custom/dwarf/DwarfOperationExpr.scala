package swam.binary.custom.dwarf

import scala.jdk.CollectionConverters._
import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

abstract class DwarfOperationExpr

case class /*opcode: 0x03*/ DW_OP_addr(addr: Int) extends DwarfOperationExpr

object LocationExpressionParser {
  def parseLocationExpression(locExpr: DWARFLocationExpression, addressSize: Int): DwarfOperationExpr = {
    if (!addressSize.equals(4)) sys.error("only parsing for LocationExpressions for the Target WASM32 are supported.")
    //ASSUMES 32BIT/4BYTE ADDRESSES

    locExpr.getExpression.toList match {
      // 0x03 = DW_OP_addr followed by 4 bytes
      case 0x03 :: b0 :: b1 :: b2 :: b3 :: Nil =>
        val addr = (b0 & 0xff) | ((b1 & 0xff) << 8) | ((b2 & 0xff) << 16) | ((b3 & 0xff) << 24)
        DW_OP_addr(addr)
      case _ => sys.error("locExpr did not follow an expected format: " + locExpr)
    }
  }
}