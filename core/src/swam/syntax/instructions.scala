/*
 * Copyright 2018 Lucas Satabin
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package swam
package syntax

import swam.syntax
import swam.syntax.VecUnopType._
import swam.syntax.VecBinopType._
import swam.syntax.VecRelopType._
import swam.syntax.VecExtractLaneType._
import swam.syntax.VecShiftopType._

sealed abstract class Inst(val opcode: OpCode)

/** A value-type constant.
  *
  * @group Category
  */
sealed abstract class AConst(val tpe: NumType, opcode: OpCode) extends Inst(opcode)
object AConst {
  def unapply(const: AConst): Option[NumType] =
    Some(const.tpe)
}

sealed trait CatchClause
object CatchClause {
  case class Catch(tag: TagIdx, lbl: LabelIdx) extends CatchClause
  case class CatchRef(tag: TagIdx, lbl: LabelIdx) extends CatchClause
  case class CatchAll(lbl: LabelIdx) extends CatchClause
  case class CatchAllRef(lbl: LabelIdx) extends CatchClause
}

case class TryTable(tpe: BlockType, catches: Vector[CatchClause], instr: Vector[Inst]) extends Inst(OpCode.TryTable)
case class Throw(tag: TagIdx) extends Inst(OpCode.Throw)
case object ThrowRef extends Inst(OpCode.ThrowRef)
/** A unary operator.
  *
  * @group Category
  */
sealed abstract class Unop(val tpe: NumType, opcode: OpCode) extends Inst(opcode)
object Unop {
  def unapply(unop: Unop): Option[NumType] =
    Some(unop.tpe)
}

sealed trait VecUnopType
object VecUnopType {
  case object IAbs extends VecUnopType
  case object INeg extends VecUnopType
  case object IPopCnt extends VecUnopType
  case object IExtaddS extends VecUnopType
  case object IExtaddU extends VecUnopType
  case object FAbs extends VecUnopType
  case object FNeg extends VecUnopType
  case object FSqrt extends VecUnopType
  case object FCeil extends VecUnopType
  case object FFloor extends VecUnopType
  case object FTrunc extends VecUnopType
  case object FNearest extends VecUnopType
  case object VNot extends VecUnopType
}

sealed abstract class VectorUnop(val shape: VectorShape, val operation: VecUnopType, opcode: Int) extends VectorInst(opcode)
object VectorUnop {
  def unapply(unop: VectorUnop): Option[(VectorShape, VecUnopType, Int)] =
    Some((unop.shape, unop.operation, unop.index))
}

/** A binary operator.
  *
  * @group Category
  */
sealed abstract class Binop(val tpe: NumType, opcode: OpCode) extends Inst(opcode)
object Binop {
  def unapply(binop: Binop): Option[NumType] =
    Some(binop.tpe)
}


sealed trait VecBinopType
object VecBinopType {
  case object IAdd extends VecBinopType
  case object ISub extends VecBinopType
  case object IMul extends VecBinopType
  case object IAddSatU extends VecBinopType
  case object IAddSatS extends VecBinopType
  case object ISubSatU extends VecBinopType
  case object ISubSatS extends VecBinopType
  case object IMinU extends VecBinopType
  case object IMinS extends VecBinopType
  case object IMaxU extends VecBinopType
  case object IMaxS extends VecBinopType
  case object IAvrgU extends VecBinopType
  case object IQ15MulrSatS extends VecBinopType
  case object ISwizzle extends VecBinopType
  case object IShuffle extends VecBinopType
  case object IDot extends VecBinopType
  case object IExtmulLowS extends VecBinopType
  case object IExtmulLowU extends VecBinopType
  case object IExtmulHighS extends VecBinopType
  case object IExtmulHighU extends VecBinopType

  case object FAdd extends VecBinopType
  case object FSub extends VecBinopType
  case object FMul extends VecBinopType
  case object FDiv extends VecBinopType
  case object FMin extends VecBinopType
  case object FMax extends VecBinopType
  case object FPMin extends VecBinopType
  case object FPMax extends VecBinopType

  case object VAnd extends VecBinopType
  case object VAndNot extends VecBinopType
  case object VOr extends VecBinopType
  case object VXor extends VecBinopType
}

sealed abstract class VectorBinop(val shape: VectorShape, val operation: VecBinopType, opcode: Int) extends VectorInst(opcode)
object VectorBinop {
  def unapply(binop: VectorBinop): Option[(VectorShape, VecBinopType, Int)] =
    Some((binop.shape, binop.operation, binop.index))
}

/** A test operator.
  *
  * @group Category
  */
sealed abstract class Testop(val tpe: NumType, opcode: OpCode) extends Inst(opcode)
object Testop {
  def unapply(testop: Testop): Option[NumType] =
    Some(testop.tpe)
}

sealed abstract class VectorTestop(val shape: VectorShape, opcode: Int) extends VectorInst(opcode)
object VectorTestop {
  def unapply(testop: VectorTestop): Option[(VectorShape, Int)] =
    Some((testop.shape, testop.index))
}

/** A relation operator.
  *
  * @group Category
  */
sealed abstract class Relop(val tpe: NumType, opcode: OpCode) extends Inst(opcode)
object Relop {
  def unapply(relop: Relop): Option[NumType] =
    Some(relop.tpe)
}

sealed abstract class VecRelopType
object VecRelopType {
  case object IEq extends VecRelopType
  case object INe extends VecRelopType
  case object ILtU extends VecRelopType
  case object ILtS extends VecRelopType
  case object ILeU extends VecRelopType
  case object ILeS extends VecRelopType
  case object IGtU extends VecRelopType
  case object IGtS extends VecRelopType
  case object IGeU extends VecRelopType
  case object IGeS extends VecRelopType
  case object FEq extends VecRelopType
  case object FNe extends VecRelopType
  case object FLt extends VecRelopType
  case object FLe extends VecRelopType
  case object FGt extends VecRelopType
  case object FGe extends VecRelopType
}

sealed abstract class VectorRelop(val shape: VectorShape, val operation: VecRelopType, opcode: Int) extends VectorInst(opcode)
object VectorRelop {
  def unapply(relop: VectorRelop): Option[(VectorShape, VecRelopType, Int)] =
    Some((relop.shape, relop.operation, relop.index))
}

/** A conversion operator.
  *
  * @group Category
  */
sealed abstract class Convertop(val from: NumType, val to: NumType, opcode: OpCode) extends Inst(opcode)
object Convertop {
  def unapply(op: Convertop): Option[(NumType, NumType)] =
    Some(op.from -> op.to)
}


sealed abstract class VectorConvertop(val shape: VectorShape, opcode: Int) extends VectorInst(opcode) {}
object VectorConvertop {
  def unapply(op: VectorConvertop): Option[(VectorShape, Int)] =
    Some((op.shape, op.index))
}

/** A vector ternary operator.
  *
  * @group Category
  */
sealed abstract class VectorTernop(val shape: VectorShape, opcode: Int) extends VectorInst(opcode)
object VectorTernop {
  def unapply(op: VectorTernop): Option[(VectorShape, Int)] =
    Some((op.shape, op.index))
}

/** A vector min max operator.
  *
  * @group Category
  */
sealed abstract class VectorMinMaxop(shape: VectorShape, operation: VecBinopType, opcode: Int) extends VectorBinop(shape, operation, opcode)
object VectorMinMaxop {
  def unapply(op: VectorMinMaxop): Option[(VectorShape, VecBinopType, Int)] =
    Some((op.shape, op.operation, op.index))
}

/** A vector saturating operator.
  *
  * @group Category
  */
sealed abstract class VectorSatBinop(shape: VectorShape, operation: VecBinopType, opcode: Int) extends VectorBinop(shape, operation, opcode)
object VectorSatBinop {
  def unapply(op: VectorSatBinop): Option[(VectorShape, VecBinopType, Int)] =
    Some((op.shape, op.operation, op.index))
}

/** A vector shift operator.
  *
  * @group Category
  */

sealed abstract class VecShiftopType
object VecShiftopType {
  case object IShl extends VecShiftopType
  case object IShrU extends VecShiftopType
  case object IShrS extends VecShiftopType
}

sealed abstract class VectorShiftop(val shape: VectorShape, val operation: VecShiftopType, opcode: Int) extends VectorInst(opcode)
object VectorShiftop {
  def unapply(op: VectorShiftop): Option[(VectorShape, Int)] =
    Some((op.shape, op.index))
}

sealed abstract class VectorSplat(val shape: VectorShape, opcode: Int) extends VectorInst(opcode) {}
object VectorSplat {
  def unapply(op: VectorSplat): Option[(VectorShape, Int)] =
    Some((op.shape, op.index))
}

sealed abstract class VectorNarrow(shape: VectorShape, opcode: Int) extends VectorConvertop(shape, opcode) {}
object VectorNarrow {
  def unapply(op: VectorNarrow): Option[(VectorShape, Int)] =
    Some((op.shape, op.index))
}

sealed abstract class VectorBitmask(val shape: VectorShape, opcode: Int) extends VectorInst(opcode) {}
object VectorBitmask {
  def unapply(op: VectorBitmask): Option[(VectorShape, Int)] =
    Some((op.shape, op.index))
}

/** A miscellanous operator.
  *
  * @group Category
  */
sealed abstract class Miscop(val index: Byte) extends Inst(OpCode.MiscOp)
object Miscop {
  def unapply(op: Miscop): Option[Byte] =
    Some(op.index)
}

sealed trait VectorShape {
  def dim: Int
  def unpack: ValType
}

object VectorShape {
  case object v128 extends VectorShape {
    val dim: Int = 128
    val unpack: ValType = VecType.V128 
  }
}

sealed trait VectorIShape extends VectorShape
object VectorIShape {
  case object i8x16 extends VectorIShape {
    val dim: Int = 16
    val unpack: ValType = NumType.I32
  }
  case object i16x8 extends VectorIShape {
    val dim: Int = 8
    val unpack: ValType = NumType.I32
  }
  case object i32x4 extends VectorIShape {
    val dim: Int = 4
    val unpack: ValType = NumType.I32
  }
  case object i64x2 extends VectorIShape {
    val dim: Int = 2
    val unpack: ValType = NumType.I64
  }
}

sealed trait VectorFShape extends VectorShape
object VectorFShape {
  case object f32x4 extends VectorFShape {
    val dim: Int = 4
    val unpack: ValType = NumType.F32
  }
  case object f64x2 extends VectorFShape {
    val dim: Int = 2
    val unpack: ValType = NumType.F64
  }
}


sealed trait VectorMemoryShape {
  val N: Int
  val M: Int
}
object VectorMemoryShape {
  case object i8x8_s extends VectorMemoryShape {
    val N: Int = 8
    val M: Int = 8
  }
  case object i8x8_u extends VectorMemoryShape {
    val N: Int = 8
    val M: Int = 8
  }
  case object i16x4_s extends VectorMemoryShape {
    val N: Int = 16
    val M: Int = 4
  }
  case object i16x4_u extends VectorMemoryShape {
    val N: Int = 16
    val M: Int = 4
  }
  case object i32x2_s extends VectorMemoryShape {
    val N: Int = 32
    val M: Int = 2
  }
  case object i32x2_u extends VectorMemoryShape {
    val N: Int = 32
    val M: Int = 2
  }
}

sealed trait VectorSplatShape {
  val N: Int
}
object VectorSplatShape {
  case object i8_splat extends VectorSplatShape {
    val N: Int = 8
  }
  case object i16_splat extends VectorSplatShape {
    val N: Int = 16
  }
  case object i32_splat extends VectorSplatShape {
    val N: Int = 32
  }
  case object i64_splat extends VectorSplatShape {
    val N: Int = 64
  }
}

sealed trait VectorZeroShape {
  val N: Int
}
object VectorZeroShape {
  case object i32_zero extends VectorZeroShape {
    val N: Int = 32
  }
  case object i64_zero extends VectorZeroShape {
    val N: Int = 64
  }
}

sealed trait VectorHalfType
object VectorHalfType {
  case object low extends VectorHalfType
  case object high extends VectorHalfType
}

sealed trait VectorSigned
object VectorSigned {
  case object signed extends VectorSigned
  case object unsigned extends VectorSigned
}

sealed abstract class VectorInst(val index: Int) extends Inst(OpCode.VectorOp)
object VectorInst {
  def unapply(op: VectorInst): Option[Int] =
    Some(op.index)
}

sealed abstract class VecExtractLaneType
object VecExtractLaneType {
  case object ExtractU extends VecExtractLaneType
  case object ExtractS extends VecExtractLaneType
  case object Extract extends VecExtractLaneType
}

sealed abstract class VectorExtractLane(val shape: VectorShape, val operation: VecExtractLaneType, opcode: Int) extends VectorInst(opcode) {
  val lane: Byte
}
object VectorExtractLane {
  def unapply(op: VectorExtractLane): Option[(VectorShape, Byte)] =
    Some((op.shape, op.lane))
}

sealed abstract class VectorReplaceLane(val shape: VectorShape, opcode: Int) extends VectorInst(opcode) {
  val lane: Byte
}
object VectorReplaceLane {
  def unapply(op: VectorReplaceLane): Option[(VectorShape, Byte)] =
    Some((op.shape, op.lane))
}

/** A saturating conversion operator.
  *
  * @group Category
  */
sealed abstract class SatConvertop(val from: NumType, val to: NumType, index: Byte) extends Miscop(index)
object SatConvertop {
  def unapply(op: SatConvertop): Option[(NumType, NumType)] =
    Some(op.from -> op.to)
}

/** v128 Vector operations
 * @group Category
 */
sealed abstract class VVectorUnop(operation: VecUnopType, opcode: Int) extends VectorUnop(VectorShape.v128, operation, opcode)
object VVectorUnop {
  def unapply(op: VVectorUnop): Option[Int] =
    Some(op.index)
}
sealed abstract class VVectorBinop(operation: VecBinopType, opcode: Int) extends VectorBinop(VectorShape.v128, operation, opcode)
object VVectorBinop {
  def unapply(op: VVectorBinop): Option[Int] =
    Some(op.index)
}
sealed abstract class VVectorTernop(opcode: Int) extends VectorTernop(VectorShape.v128, opcode)
object VVectorTernop {
  def unapply(op: VVectorTernop): Option[Int] =
    Some(op.index)
}
sealed abstract class VVectorTestop(opcode: Int) extends VectorTestop(VectorShape.v128, opcode)
object VVectorTestop {
  def unapply(op: VVectorTestop): Option[Int] =
    Some(op.index)
}

/** A integer unary operator.
  *
  * @group Category
  */
sealed abstract class IUnop(tpe: NumType, opcode: OpCode) extends Unop(tpe, opcode)

sealed abstract class IVectorUnop(shape: VectorIShape, operation: VecUnopType, opcode: Int) extends VectorUnop(shape, operation, opcode)

/** A integer binary operator.
  *
  * @group Category
  */
sealed abstract class IBinop(tpe: NumType, opcode: OpCode) extends Binop(tpe, opcode)

sealed abstract class IVectorBinop(shape: VectorIShape, operation: VecBinopType, opcode: Int) extends VectorBinop(shape, operation, opcode)

sealed abstract class IVectorSatBinop(shape: VectorIShape, operation: VecBinopType, opcode: Int) extends VectorSatBinop(shape, operation, opcode)

/** A integer test operator.
  *
  * @group Category
  */
sealed abstract class ITestop(tpe: NumType, opcode: OpCode) extends Testop(tpe, opcode)

sealed abstract class IVectorTestop(shape: VectorIShape, val operation: VecTestopType, opcode: Int) extends VectorTestop(shape, opcode)

sealed trait VecTestopType
object VecTestopType {
  case object AllTrue extends VecTestopType
}

/** A integer relation operator.
  *
  * @group Category
  */
sealed abstract class IRelop(tpe: NumType, opcode: OpCode) extends Relop(tpe, opcode)

sealed abstract class IVectorRelop(tpe: VectorIShape, operation: VecRelopType, opcode: Int) extends VectorRelop(tpe, operation, opcode)

sealed abstract class IVectorMinMaxop(tpe: VectorIShape, operation: VecBinopType, opcode: Int) extends VectorMinMaxop(tpe, operation, opcode)

sealed abstract class IVectorShiftop(tpe: VectorIShape, operation: VecShiftopType, opcode: Int) extends VectorShiftop(tpe, operation, opcode)
/** A floating-point unary operator.
  *
  * @group Category
  */
sealed abstract class FUnop(tpe: NumType, opcode: OpCode) extends Unop(tpe, opcode)

sealed abstract class FVectorUnop(tpe: VectorFShape, operation: VecUnopType, opcode: Int) extends VectorUnop(tpe, operation, opcode)

/** A floating-point binary operator.
  *
  * @group Category
  */
sealed abstract class FBinop(tpe: NumType, opcode: OpCode) extends Binop(tpe, opcode)

sealed abstract class FVectorBinop(tpe: VectorFShape, operation: VecBinopType, opcode: Int) extends VectorBinop(tpe, operation, opcode)

/** A floating-point relation operator.
  *
  * @group Category
  */
sealed abstract class FRelop(tpe: NumType, opcode: OpCode) extends Relop(tpe, opcode)
sealed abstract class FVectorRelop(tpe: VectorFShape, operation: VecRelopType, opcode: Int) extends VectorRelop(tpe, operation, opcode)

/** A memory loading/storing instruction.
  *
  * @group Category
  */
sealed abstract class MemoryInst(opcode: OpCode) extends Inst(opcode) {
  val offset: Int
  val align: Int
}

object MemoryInst {
  def unapply(inst: MemoryInst): Option[(Int, Int)] =
    Some(inst.align -> inst.offset)
}

sealed abstract class MemoryMiscOp(index: Byte) extends Miscop(index)

object MemoryMiscOp {
  def unapply(op: MemoryMiscOp): Option[Byte] =
    Some(op.index)
}

sealed abstract class VectorLoadInst(opcode: Int) extends VectorInst(opcode) {
  val align: Int
  val offset: Int
}
object VectorLoadInst {
  def unapply(op: VectorLoadInst): Option[(Int, Int)] =
    Some((op.align, op.offset))
}

/** A memory loading instruction.
  *
  * @group Category
  */
sealed abstract class LoadInst(val tpe: NumType, opcode: OpCode) extends MemoryInst(opcode)
object Load {
  def unapply(op: LoadInst): Option[(NumType, Int, Int)] =
    Some((op.tpe, op.align, op.offset))
}

/** A sized memory loading instruction.
  *
  * @group Category
  */
sealed abstract class LoadNInst(val tpe: NumType, val n: Int, opcode: OpCode) extends MemoryInst(opcode)
object LoadN {
  def unapply(op: LoadNInst): Option[(NumType, Int, Int, Int)] =
    Some((op.tpe, op.n, op.align, op.offset))
}

/** A vector loading instruction.
  *
  * @group Category
  */
sealed abstract class LoadVector(val shape: VectorMemoryShape, opcode: Int) extends VectorLoadInst(opcode) {
  val align: Int
  val offset: Int
}
object LoadVector {
  def unapply(op: LoadVector): Option[(VectorMemoryShape, Int, Int)] =
    Some((op.shape, op.align, op.offset))
}

sealed abstract class LoadVectorSplat(val shape: VectorSplatShape, opcode: Int) extends VectorLoadInst(opcode) {
  val align: Int
  val offset: Int
}
object LoadVectorSplat {
  def unapply(op: LoadVectorSplat): Option[(VectorSplatShape, Int, Int)] =
    Some((op.shape, op.align, op.offset))
}

sealed abstract class LoadVectorZero(val shape: VectorZeroShape, opcode: Int) extends VectorLoadInst(opcode) {
  val align: Int
  val offset: Int
}
object LoadVectorZero {
  def unapply(op: LoadVectorZero): Option[(VectorZeroShape, Int, Int)] =
    Some((op.shape, op.align, op.offset))
}

/**
 *  A vector lane loading instruction.
 * @group Category
 */
sealed abstract class LoadVectorLane(val laneWidth: Int, opcode: Int) extends VectorLoadInst(opcode) {
  val lane: Byte
  val align: Int
  val offset: Int
}

object LoadVectorLane {
  def unapply(op: LoadVectorLane): Option[(Int, Byte, Int, Int)] =
    Some((op.laneWidth, op.lane, op.align, op.offset))
}

/** A memory storing instruction.
  *
  * @group Category
  */
sealed abstract class StoreInst(val tpe: NumType, opcode: OpCode) extends MemoryInst(opcode)
object Store {
  def unapply(op: StoreInst): Option[(NumType, Int, Int)] =
    Some((op.tpe, op.align, op.offset))
}

/** A sized memory storing instruction.
  *
  * @group Category
  */
sealed abstract class StoreNInst(val tpe: NumType, val n: Int, opcode: OpCode) extends MemoryInst(opcode)
object StoreN {
  def unapply(op: StoreNInst): Option[(NumType, Int, Int, Int)] =
    Some((op.tpe, op.n, op.align, op.offset))
}

sealed abstract class VectorStoreInst(opcode: Int) extends VectorInst(opcode) {
  val align: Int
  val offset: Int
}
object VectorStoreInst {
  def unapply(op: VectorStoreInst): Option[(Int, Int)] =
    Some((op.align, op.offset))
}

/** A vector storing instruction.
  *
  * @group Category
  */
sealed abstract class StoreVector(opcode: Int) extends VectorStoreInst(opcode) {
  val align: Int
  val offset: Int
}
object StoreVector {
  def unapply(op: StoreVector): Option[(Int, Int)] =
    Some((op.align, op.offset))
}

/** A vector lane storing instruction.
  *
  * @group Category
  */
sealed abstract class StoreVectorLane(val laneWidth: Int, opcode: Int) extends VectorStoreInst(opcode) {
  val lane: Byte
  val align: Int
  val offset: Int
}
object StoreVectorLane {
  def unapply(op: StoreVectorLane): Option[(Int, Byte, Int, Int)] =
    Some((op.laneWidth, op.lane, op.align, op.offset))
}

/** A variable instruction.
  *
  * @group Category
  */
sealed abstract class VarInst(opcode: OpCode) extends Inst(opcode) {
  val idx: Int
}

object VarInst {
  def unapply(op: VarInst): Option[Int] =
    Some(op.idx)
}

/** A table instruction.
 *
 * @group Category
 */

sealed abstract class TableInst(opcode: OpCode) extends Inst(opcode) {
  val idx: Int
}

object TableInst {
  def unapply(op: TableInst): Option[Int] =
    Some(op.idx)

}

sealed abstract class TableMiscOp(index: Byte) extends Miscop(index) {
  val idx: Int
}

object TableMiscOp {
  def unapply(op: TableMiscOp): Option[(Byte, Int)] =
    Some((op.index, op.idx))
}

/** A reference instruction.
 *
 * @group Category
 */
sealed abstract class ReferenceInst(opcode: OpCode) extends Inst(opcode) {
}

object ReferenceInst {
  def unapply(op: ReferenceInst): Option[Int] =
    Some(op.opcode)
}

/** [[NumType.I32]] related instruction.
  *
  * @group Category
  */
object i32 {

  case class Const(v: Int) extends AConst(NumType.I32, OpCode.I32Const)

  case object Clz extends IUnop(NumType.I32, OpCode.I32Clz)
  case object Ctz extends IUnop(NumType.I32, OpCode.I32Ctz)
  case object Popcnt extends IUnop(NumType.I32, OpCode.I32Popcnt)
  case object Extend8S extends IUnop(NumType.I32, OpCode.I32Extend8S)
  case object Extend16S extends IUnop(NumType.I32, OpCode.I32Extend16S)

  case object Add extends IBinop(NumType.I32, OpCode.I32Add)
  case object Sub extends IBinop(NumType.I32, OpCode.I32Sub)
  case object Mul extends IBinop(NumType.I32, OpCode.I32Mul)
  case object DivS extends IBinop(NumType.I32, OpCode.I32DivS)
  case object DivU extends IBinop(NumType.I32, OpCode.I32DivU)
  case object RemS extends IBinop(NumType.I32, OpCode.I32RemS)
  case object RemU extends IBinop(NumType.I32, OpCode.I32RemU)
  case object And extends IBinop(NumType.I32, OpCode.I32And)
  case object Or extends IBinop(NumType.I32, OpCode.I32Or)
  case object Xor extends IBinop(NumType.I32, OpCode.I32Xor)
  case object Shl extends IBinop(NumType.I32, OpCode.I32Shl)
  case object ShrS extends IBinop(NumType.I32, OpCode.I32ShrS)
  case object ShrU extends IBinop(NumType.I32, OpCode.I32ShrU)
  case object Rotl extends IBinop(NumType.I32, OpCode.I32Rotl)
  case object Rotr extends IBinop(NumType.I32, OpCode.I32Rotr)

  case object Eqz extends ITestop(NumType.I32, OpCode.I32Eqz)

  case object Eq extends IRelop(NumType.I32, OpCode.I32Eq)
  case object Ne extends IRelop(NumType.I32, OpCode.I32Ne)
  case object LtS extends IRelop(NumType.I32, OpCode.I32LtS)
  case object LtU extends IRelop(NumType.I32, OpCode.I32LtU)
  case object GtS extends IRelop(NumType.I32, OpCode.I32GtS)
  case object GtU extends IRelop(NumType.I32, OpCode.I32GtU)
  case object LeS extends IRelop(NumType.I32, OpCode.I32LeS)
  case object LeU extends IRelop(NumType.I32, OpCode.I32LeU)
  case object GeS extends IRelop(NumType.I32, OpCode.I32GeS)
  case object GeU extends IRelop(NumType.I32, OpCode.I32GeU)

  case object WrapI64 extends Convertop(NumType.I64, NumType.I32, OpCode.I32WrapI64)

  case object TruncSF32 extends Convertop(NumType.F32, NumType.I32, OpCode.I32TruncSF32)
  case object TruncUF32 extends Convertop(NumType.F32, NumType.I32, OpCode.I32TruncUF32)
  case object TruncSF64 extends Convertop(NumType.F64, NumType.I32, OpCode.I32TruncSF64)
  case object TruncUF64 extends Convertop(NumType.F64, NumType.I32, OpCode.I32TruncUF64)

  case object TruncSatSF32 extends SatConvertop(NumType.F32, NumType.I32, 0x00)
  case object TruncSatUF32 extends SatConvertop(NumType.F32, NumType.I32, 0x01)
  case object TruncSatSF64 extends SatConvertop(NumType.F64, NumType.I32, 0x02)
  case object TruncSatUF64 extends SatConvertop(NumType.F64, NumType.I32, 0x03)

  case object ReinterpretF32 extends Convertop(NumType.F32, NumType.I32, OpCode.I32ReinterpretF32)

  case class Load(align: Int, offset: Int) extends LoadInst(NumType.I32, OpCode.I32Load)
  case class Store(align: Int, offset: Int) extends StoreInst(NumType.I32, OpCode.I32Store)

  case class Load8S(align: Int, offset: Int) extends LoadNInst(NumType.I32, 8, OpCode.I32Load8S)
  case class Load8U(align: Int, offset: Int) extends LoadNInst(NumType.I32, 8, OpCode.I32Load8U)
  case class Load16S(align: Int, offset: Int) extends LoadNInst(NumType.I32, 16, OpCode.I32Load16S)
  case class Load16U(align: Int, offset: Int) extends LoadNInst(NumType.I32, 16, OpCode.I32Load16U)

  case class Store8(align: Int, offset: Int) extends StoreNInst(NumType.I32, 8, OpCode.I32Store8)
  case class Store16(align: Int, offset: Int) extends StoreNInst(NumType.I32, 16, OpCode.I32Store16)

}

/** [[NumType.I64]] related instruction.
  *
  * @group Category
  */
object i64 {

  case class Const(v: Long) extends AConst(NumType.I64, OpCode.I64Const)

  case object Clz extends IUnop(NumType.I64, OpCode.I64Clz)
  case object Ctz extends IUnop(NumType.I64, OpCode.I64Ctz)
  case object Popcnt extends IUnop(NumType.I64, OpCode.I64Popcnt)
  case object Extend8S extends IUnop(NumType.I64, OpCode.I64Extend8S)
  case object Extend16S extends IUnop(NumType.I64, OpCode.I64Extend16S)
  case object Extend32S extends IUnop(NumType.I64, OpCode.I64Extend32S)

  case object Add extends IBinop(NumType.I64, OpCode.I64Add)
  case object Sub extends IBinop(NumType.I64, OpCode.I64Sub)
  case object Mul extends IBinop(NumType.I64, OpCode.I64Mul)
  case object DivS extends IBinop(NumType.I64, OpCode.I64DivS)
  case object DivU extends IBinop(NumType.I64, OpCode.I64DivU)
  case object RemS extends IBinop(NumType.I64, OpCode.I64RemS)
  case object RemU extends IBinop(NumType.I64, OpCode.I64RemU)
  case object And extends IBinop(NumType.I64, OpCode.I64And)
  case object Or extends IBinop(NumType.I64, OpCode.I64Or)
  case object Xor extends IBinop(NumType.I64, OpCode.I64Xor)
  case object Shl extends IBinop(NumType.I64, OpCode.I64Shl)
  case object ShrS extends IBinop(NumType.I64, OpCode.I64ShrS)
  case object ShrU extends IBinop(NumType.I64, OpCode.I64ShrU)
  case object Rotl extends IBinop(NumType.I64, OpCode.I64Rotl)
  case object Rotr extends IBinop(NumType.I64, OpCode.I64Rotr)

  case object Eqz extends ITestop(NumType.I64, OpCode.I64Eqz)

  case object Eq extends IRelop(NumType.I64, OpCode.I64Eq)
  case object Ne extends IRelop(NumType.I64, OpCode.I64Ne)
  case object LtS extends IRelop(NumType.I64, OpCode.I64LtS)
  case object LtU extends IRelop(NumType.I64, OpCode.I64LtU)
  case object GtS extends IRelop(NumType.I64, OpCode.I64GtS)
  case object GtU extends IRelop(NumType.I64, OpCode.I64GtU)
  case object LeS extends IRelop(NumType.I64, OpCode.I64LeS)
  case object LeU extends IRelop(NumType.I64, OpCode.I64LeU)
  case object GeS extends IRelop(NumType.I64, OpCode.I64GeS)
  case object GeU extends IRelop(NumType.I64, OpCode.I64GeU)

  case object ExtendSI32 extends Convertop(NumType.I32, NumType.I64, OpCode.I64ExtendSI32)
  case object ExtendUI32 extends Convertop(NumType.I32, NumType.I64, OpCode.I64ExtendUI32)

  case object TruncSF32 extends Convertop(NumType.F32, NumType.I64, OpCode.I64TruncSF32)
  case object TruncUF32 extends Convertop(NumType.F32, NumType.I64, OpCode.I64TruncUF32)
  case object TruncSF64 extends Convertop(NumType.F64, NumType.I64, OpCode.I64TruncSF64)
  case object TruncUF64 extends Convertop(NumType.F64, NumType.I64, OpCode.I64TruncUF64)

  case object TruncSatSF32 extends SatConvertop(NumType.F32, NumType.I64, 0x04)
  case object TruncSatUF32 extends SatConvertop(NumType.F32, NumType.I64, 0x05)
  case object TruncSatSF64 extends SatConvertop(NumType.F64, NumType.I64, 0x06)
  case object TruncSatUF64 extends SatConvertop(NumType.F64, NumType.I64, 0x07)

  case object ReinterpretF64 extends Convertop(NumType.F64, NumType.I64, OpCode.I64ReinterpretF64)

  case class Load(align: Int, offset: Int) extends LoadInst(NumType.I64, OpCode.I64Load)
  case class Store(align: Int, offset: Int) extends StoreInst(NumType.I64, OpCode.I64Store)

  case class Load8S(align: Int, offset: Int) extends LoadNInst(NumType.I64, 8, OpCode.I64Load8S)
  case class Load8U(align: Int, offset: Int) extends LoadNInst(NumType.I64, 8, OpCode.I64Load8U)
  case class Load16S(align: Int, offset: Int) extends LoadNInst(NumType.I64, 16, OpCode.I64Load16S)
  case class Load16U(align: Int, offset: Int) extends LoadNInst(NumType.I64, 16, OpCode.I64Load16U)
  case class Load32S(align: Int, offset: Int) extends LoadNInst(NumType.I64, 32, OpCode.I64Load32S)
  case class Load32U(align: Int, offset: Int) extends LoadNInst(NumType.I64, 32, OpCode.I64Load32U)

  case class Store8(align: Int, offset: Int) extends StoreNInst(NumType.I64, 8, OpCode.I64Store8)
  case class Store16(align: Int, offset: Int) extends StoreNInst(NumType.I64, 16, OpCode.I64Store16)
  case class Store32(align: Int, offset: Int) extends StoreNInst(NumType.I64, 32, OpCode.I64Store32)

}

/** [[NumType.F32]] related instruction.
  *
  * @group Category
  */
object f32 {

  case class Const(v: Float) extends AConst(NumType.F32, OpCode.F32Const)

  case object Abs extends FUnop(NumType.F32, OpCode.F32Abs)
  case object Neg extends FUnop(NumType.F32, OpCode.F32Neg)
  case object Sqrt extends FUnop(NumType.F32, OpCode.F32Sqrt)
  case object Ceil extends FUnop(NumType.F32, OpCode.F32Ceil)
  case object Floor extends FUnop(NumType.F32, OpCode.F32Floor)
  case object Trunc extends FUnop(NumType.F32, OpCode.F32Trunc)
  case object Nearest extends FUnop(NumType.F32, OpCode.F32Nearest)

  case object Add extends FBinop(NumType.F32, OpCode.F32Add)
  case object Sub extends FBinop(NumType.F32, OpCode.F32Sub)
  case object Mul extends FBinop(NumType.F32, OpCode.F32Mul)
  case object Div extends FBinop(NumType.F32, OpCode.F32Div)
  case object Min extends FBinop(NumType.F32, OpCode.F32Min)
  case object Max extends FBinop(NumType.F32, OpCode.F32Max)
  case object Copysign extends FBinop(NumType.F32, OpCode.F32Copysign)

  case object Eq extends FRelop(NumType.F32, OpCode.F32Eq)
  case object Ne extends FRelop(NumType.F32, OpCode.F32Ne)
  case object Lt extends FRelop(NumType.F32, OpCode.F32Lt)
  case object Gt extends FRelop(NumType.F32, OpCode.F32Gt)
  case object Le extends FRelop(NumType.F32, OpCode.F32Le)
  case object Ge extends FRelop(NumType.F32, OpCode.F32Ge)

  case object DemoteF64 extends Convertop(NumType.F64, NumType.F32, OpCode.F32DemoteF64)

  case object ConvertSI32 extends Convertop(NumType.I32, NumType.F32, OpCode.F32ConvertSI32)
  case object ConvertUI32 extends Convertop(NumType.I32, NumType.F32, OpCode.F32ConvertUI32)
  case object ConvertSI64 extends Convertop(NumType.I64, NumType.F32, OpCode.F32ConvertSI64)
  case object ConvertUI64 extends Convertop(NumType.I64, NumType.F32, OpCode.F32ConvertUI64)

  case object ReinterpretI32 extends Convertop(NumType.I32, NumType.F32, OpCode.F32ReinterpretI32)

  case class Load(align: Int, offset: Int) extends LoadInst(NumType.F32, OpCode.F32Load)
  case class Store(align: Int, offset: Int) extends StoreInst(NumType.F32, OpCode.F32Store)

}

/** [[NumType.F64]] related instruction.
  *
  * @group Category
  */
object f64 {

  case class Const(v: Double) extends AConst(NumType.F64, OpCode.F64Const)

  case object Abs extends FUnop(NumType.F64, OpCode.F64Abs)
  case object Neg extends FUnop(NumType.F64, OpCode.F64Neg)
  case object Sqrt extends FUnop(NumType.F64, OpCode.F64Sqrt)
  case object Ceil extends FUnop(NumType.F64, OpCode.F64Ceil)
  case object Floor extends FUnop(NumType.F64, OpCode.F64Floor)
  case object Trunc extends FUnop(NumType.F64, OpCode.F64Trunc)
  case object Nearest extends FUnop(NumType.F64, OpCode.F64Nearest)

  case object Add extends FBinop(NumType.F64, OpCode.F64Add)
  case object Sub extends FBinop(NumType.F64, OpCode.F64Sub)
  case object Mul extends FBinop(NumType.F64, OpCode.F64Mul)
  case object Div extends FBinop(NumType.F64, OpCode.F64Div)
  case object Min extends FBinop(NumType.F64, OpCode.F64Min)
  case object Max extends FBinop(NumType.F64, OpCode.F64Max)
  case object Copysign extends FBinop(NumType.F64, OpCode.F64Copysign)

  case object Eq extends FRelop(NumType.F64, OpCode.F64Eq)
  case object Ne extends FRelop(NumType.F64, OpCode.F64Ne)
  case object Lt extends FRelop(NumType.F64, OpCode.F64Lt)
  case object Gt extends FRelop(NumType.F64, OpCode.F64Gt)
  case object Le extends FRelop(NumType.F64, OpCode.F64Le)
  case object Ge extends FRelop(NumType.F64, OpCode.F64Ge)

  case object PromoteF32 extends Convertop(NumType.F32, NumType.F64, OpCode.F64PromoteF32)

  case object ConvertSI32 extends Convertop(NumType.I32, NumType.F64, OpCode.F64ConvertSI32)
  case object ConvertUI32 extends Convertop(NumType.I32, NumType.F64, OpCode.F64ConvertUI32)
  case object ConvertSI64 extends Convertop(NumType.I64, NumType.F64, OpCode.F64ConvertSI64)
  case object ConvertUI64 extends Convertop(NumType.I64, NumType.F64, OpCode.F64ConvertUI64)

  case object ReinterpretI64 extends Convertop(NumType.I64, NumType.F64, OpCode.F64ReinterpretI64)

  case class Load(align: Int, offset: Int) extends LoadInst(NumType.F64, OpCode.F64Load)
  case class Store(align: Int, offset: Int) extends StoreInst(NumType.F64, OpCode.F64Store)

}

/** Vector related instructions.
  *
  *  @group Category
  */
object v128 {
  case class Load(align: Int, offset: Int) extends VectorLoadInst(0)
  case class Load8x8S(align: Int, offset: Int) extends LoadVector(VectorMemoryShape.i8x8_s, 1)
  case class Load8x8U(align: Int, offset: Int) extends LoadVector(VectorMemoryShape.i8x8_u, 2)
  case class Load16x4S(align: Int, offset: Int) extends LoadVector(VectorMemoryShape.i16x4_s, 3)
  case class Load16x4U(align: Int, offset: Int) extends LoadVector(VectorMemoryShape.i16x4_u, 4)
  case class Load32x2S(align: Int, offset: Int) extends LoadVector(VectorMemoryShape.i32x2_s, 5)
  case class Load32x2U(align: Int, offset: Int) extends LoadVector(VectorMemoryShape.i32x2_u, 6)
  case class Load8Splat(align: Int, offset: Int) extends LoadVectorSplat(VectorSplatShape.i8_splat, 7)
  case class Load16Splat(align: Int, offset: Int) extends LoadVectorSplat(VectorSplatShape.i16_splat, 8)
  case class Load32Splat(align: Int, offset: Int) extends LoadVectorSplat(VectorSplatShape.i32_splat, 9)
  case class Load64Splat(align: Int, offset: Int) extends LoadVectorSplat(VectorSplatShape.i64_splat, 10)
  case class Load32Zero(align: Int, offset: Int) extends LoadVectorZero(VectorZeroShape.i32_zero, 92)
  case class Load64Zero(align: Int, offset: Int) extends LoadVectorZero(VectorZeroShape.i64_zero, 93)
  case class Store(align: Int, offset: Int) extends StoreVector(11)
  case class Load8Lane(align: Int, offset: Int, lane: Byte) extends LoadVectorLane(laneWidth = 8, 84)
  case class Load16Lane(align: Int, offset: Int, lane: Byte) extends LoadVectorLane(laneWidth = 16, 85)
  case class Load32Lane(align: Int, offset: Int, lane: Byte) extends LoadVectorLane(laneWidth = 32, 86)
  case class Load64Lane(align: Int, offset: Int, lane: Byte) extends LoadVectorLane(laneWidth = 64, 87)
  case class Store8Lane(align: Int, offset: Int, lane: Byte) extends StoreVectorLane(laneWidth = 8, 88)
  case class Store16Lane(align: Int, offset: Int, lane: Byte) extends StoreVectorLane(laneWidth = 16, 89)
  case class Store32Lane(align: Int, offset: Int, lane: Byte) extends StoreVectorLane(laneWidth = 32, 90)
  case class Store64Lane(align: Int, offset: Int, lane: Byte) extends StoreVectorLane(laneWidth = 64, 91)

  case class Const(bytes: Array[Byte]) extends VectorInst(12) {
    require(bytes.length == 16, "v128.Const must have exactly 16 bytes")
  }
  case object Not extends VVectorUnop(VNot, 77)
  case object And extends VVectorBinop(VAnd, 78)
  case object AndNot extends VVectorBinop(VAndNot, 79)
  case object Or extends VVectorBinop(VOr, 80)
  case object Xor extends VVectorBinop(VXor, 81)
  case object BitSelect extends VVectorTernop(82)
  case object AnyTrue extends VVectorTestop(83)
}

object i8x16 {
  case class ExtractLaneS(lane: LaneIdx) extends VectorExtractLane(VectorIShape.i8x16, ExtractS, 21)
  case class ExtractLaneU(lane: LaneIdx) extends VectorExtractLane(VectorIShape.i8x16, ExtractU, 22)
  case class ReplaceLane(lane: LaneIdx) extends VectorReplaceLane(VectorIShape.i8x16, 23)
  case class Shuffle(lanes: Vector[Byte]) extends IVectorBinop(VectorIShape.i8x16, IShuffle, 13) {
    require(lanes.length == 16, "i8x16.Shuffle must have exactly 16 lanes")
  }
  case object Swizzle extends IVectorBinop(VectorIShape.i8x16, ISwizzle, 14)
  case object Splat extends VectorSplat(VectorIShape.i8x16, 15)
  case object Eq   extends IVectorRelop(VectorIShape.i8x16, IEq, 35)
  case object Ne   extends IVectorRelop(VectorIShape.i8x16, INe, 36)
  case object LtS  extends IVectorRelop(VectorIShape.i8x16, ILtS, 37)
  case object LtU  extends IVectorRelop(VectorIShape.i8x16, ILtU, 38)
  case object GtS  extends IVectorRelop(VectorIShape.i8x16, IGtS, 39)
  case object GtU  extends IVectorRelop(VectorIShape.i8x16, IGtU, 40)
  case object LeS  extends IVectorRelop(VectorIShape.i8x16, ILeS, 41)
  case object LeU  extends IVectorRelop(VectorIShape.i8x16, ILeU, 42)
  case object GeS  extends IVectorRelop(VectorIShape.i8x16, IGeS, 43)
  case object GeU  extends IVectorRelop(VectorIShape.i8x16, IGeU, 44)
  case object Abs extends IVectorUnop(VectorIShape.i8x16, IAbs, 96)
  case object Neg extends IVectorUnop(VectorIShape.i8x16, INeg, 97)
  case object Popcnt extends VectorUnop(VectorIShape.i8x16, IPopCnt, 98)
  case object AllTrue extends IVectorTestop(VectorIShape.i8x16, VecTestopType.AllTrue, 99)
  case object Bitmask extends VectorBitmask(VectorIShape.i8x16, 100)
  case object NarrowI16x8S extends VectorNarrow(VectorIShape.i8x16, 101)
  case object NarrowI16x8U extends VectorNarrow(VectorIShape.i8x16, 102)
  case object Shl extends IVectorShiftop(VectorIShape.i8x16, IShl, 107)
  case object ShrS extends IVectorShiftop(VectorIShape.i8x16, IShrS, 108)
  case object ShrU extends IVectorShiftop(VectorIShape.i8x16, IShrU, 109)
  case object Add extends IVectorBinop(VectorIShape.i8x16, IAdd, 110)
  case object AddSatS extends IVectorSatBinop(VectorIShape.i8x16, IAddSatS, 111)
  case object AddSatU extends IVectorSatBinop(VectorIShape.i8x16, IAddSatU, 112)
  case object Sub extends IVectorBinop(VectorIShape.i8x16, ISub, 113)
  case object SubSatS extends IVectorSatBinop(VectorIShape.i8x16, ISubSatS, 114)
  case object SubSatU extends IVectorSatBinop(VectorIShape.i8x16, ISubSatU, 115)
  case object MinS extends IVectorMinMaxop(VectorIShape.i8x16, IMinS, 118)
  case object MinU extends IVectorMinMaxop(VectorIShape.i8x16, IMinU, 119)
  case object MaxS extends IVectorMinMaxop(VectorIShape.i8x16, IMaxS, 120)
  case object MaxU extends IVectorMinMaxop(VectorIShape.i8x16, IMaxU, 121)
  case object AvgrU extends IVectorBinop(VectorIShape.i8x16, IAvrgU, 123)
  case object RelaxedSwizzle extends VectorInst(0x100)
  case object RelaxedLaneselect extends VectorInst(0x109)
}

object i16x8 {
  case class ExtractLaneS(lane: LaneIdx) extends VectorExtractLane(VectorIShape.i16x8, ExtractS, 24)
  case class ExtractLaneU(lane: LaneIdx) extends VectorExtractLane(VectorIShape.i16x8, ExtractU, 25)
  case class ReplaceLane(lane: LaneIdx) extends VectorReplaceLane(VectorIShape.i16x8, 26)

  case object Splat extends VectorSplat(VectorIShape.i16x8, 16)
  case object Eq   extends IVectorRelop(VectorIShape.i16x8, IEq, 45)
  case object Ne   extends IVectorRelop(VectorIShape.i16x8, INe, 46)
  case object LtS  extends IVectorRelop(VectorIShape.i16x8, ILtS, 47)
  case object LtU  extends IVectorRelop(VectorIShape.i16x8, ILtU, 48)
  case object GtS  extends IVectorRelop(VectorIShape.i16x8, IGtS, 49)
  case object GtU  extends IVectorRelop(VectorIShape.i16x8, IGtU, 50)
  case object LeS  extends IVectorRelop(VectorIShape.i16x8, ILeS, 51)
  case object LeU  extends IVectorRelop(VectorIShape.i16x8, ILeU, 52)
  case object GeS  extends IVectorRelop(VectorIShape.i16x8, IGeS, 53)
  case object GeU  extends IVectorRelop(VectorIShape.i16x8, IGeU, 54)
  case object ExtaddPairwiseI8x16S extends IVectorUnop(VectorIShape.i8x16, IExtaddS, 124)
  case object ExtaddPairwiseI8x16U extends IVectorUnop(VectorIShape.i8x16, IExtaddU, 125)
  case object Abs extends IVectorUnop(VectorIShape.i16x8, IAbs, 128)
  case object Neg extends IVectorUnop(VectorIShape.i16x8, INeg, 129)
  case object Q15MulrSatS extends IVectorBinop(VectorIShape.i16x8, IQ15MulrSatS, 130)
  case object AllTrue extends IVectorTestop(VectorIShape.i16x8, VecTestopType.AllTrue, 131)
  case object Bitmask extends VectorBitmask(VectorIShape.i16x8, 132)
  case object NarrowI32x4S extends VectorNarrow(VectorIShape.i16x8, 133)
  case object NarrowI32x4U extends VectorNarrow(VectorIShape.i16x8, 134)
  case object ExtendLowI8x16S extends VectorConvertop(VectorIShape.i16x8, 135)
  case object ExtendHighI8x16S extends VectorConvertop(VectorIShape.i16x8, 136)
  case object ExtendLowI8x16U extends VectorConvertop(VectorIShape.i16x8, 137)
  case object ExtendHighI8x16U extends VectorConvertop(VectorIShape.i16x8, 138)
  case object Shl extends IVectorShiftop(VectorIShape.i16x8, IShl, 139)
  case object ShrS extends IVectorShiftop(VectorIShape.i16x8, IShrS, 140)
  case object ShrU extends IVectorShiftop(VectorIShape.i16x8, IShrU, 141)
  case object Add extends IVectorBinop(VectorIShape.i16x8, IAdd, 142)
  case object AddSatS extends IVectorSatBinop(VectorIShape.i16x8, IAddSatS, 143)
  case object AddSatU extends IVectorSatBinop(VectorIShape.i16x8, IAddSatU, 144)
  case object Sub extends IVectorBinop(VectorIShape.i16x8, ISub, 145)
  case object SubSatS extends IVectorSatBinop(VectorIShape.i16x8, ISubSatS, 146)
  case object SubSatU extends IVectorSatBinop(VectorIShape.i16x8, ISubSatU, 147)
  case object Mul extends IVectorBinop(VectorIShape.i16x8, IMul, 149)
  case object MinS extends IVectorMinMaxop(VectorIShape.i16x8, IMinS, 150)
  case object MinU extends IVectorMinMaxop(VectorIShape.i16x8, IMinU, 151)
  case object MaxS extends IVectorMinMaxop(VectorIShape.i16x8, IMaxS, 152)
  case object MaxU extends IVectorMinMaxop(VectorIShape.i16x8, IMaxU, 153)
  case object AvgrU extends IVectorBinop(VectorIShape.i16x8, IAvrgU, 155)
  case object ExtmulLowI8x16S  extends IVectorBinop(VectorIShape.i16x8, IExtmulLowS, 156)
  case object ExtmulHighI8x16S extends IVectorBinop(VectorIShape.i16x8, IExtmulHighS, 157)
  case object ExtmulLowI8x16U  extends IVectorBinop(VectorIShape.i16x8, IExtmulLowU, 158)
  case object ExtmulHighI8x16U extends IVectorBinop(VectorIShape.i16x8, IExtmulHighU, 159)
  case object RelaxedLaneselect extends VectorInst(0x10a)
  case object RelaxedQ15MulrS extends VectorInst(0x111)
  case object RelaxedDotI8x16I7x16S extends VectorInst(0x112)
}

object i32x4 {
  case class ExtractLane(lane: LaneIdx) extends VectorExtractLane(VectorIShape.i32x4, Extract, 27)
  case class ReplaceLane(lane: LaneIdx) extends VectorReplaceLane(VectorIShape.i32x4, 28)

  case object Splat extends VectorSplat(VectorIShape.i32x4, 17)
  case object Eq   extends IVectorRelop(VectorIShape.i32x4, IEq, 55)
  case object Ne   extends IVectorRelop(VectorIShape.i32x4, INe, 56)
  case object LtS  extends IVectorRelop(VectorIShape.i32x4, ILtS, 57)
  case object LtU  extends IVectorRelop(VectorIShape.i32x4, ILtU, 58)
  case object GtS  extends IVectorRelop(VectorIShape.i32x4, IGtS, 59)
  case object GtU  extends IVectorRelop(VectorIShape.i32x4, IGtU, 60)
  case object LeS  extends IVectorRelop(VectorIShape.i32x4, ILeS, 61)
  case object LeU  extends IVectorRelop(VectorIShape.i32x4, ILeU, 62)
  case object GeS  extends IVectorRelop(VectorIShape.i32x4, IGeS, 63)
  case object GeU  extends IVectorRelop(VectorIShape.i32x4, IGeU, 64)
  case object ExtaddPairwiseI16x8S extends IVectorUnop(VectorIShape.i16x8, IExtaddS, 126)
  case object ExtaddPairwiseI16x8U extends IVectorUnop(VectorIShape.i16x8, IExtaddU, 127)
  case object Abs extends IVectorUnop(VectorIShape.i32x4, IAbs, 160)
  case object Neg extends IVectorUnop(VectorIShape.i32x4, INeg, 161)
  case object AllTrue extends IVectorTestop(VectorIShape.i32x4, VecTestopType.AllTrue, 163)
  case object Bitmask extends VectorBitmask(VectorIShape.i32x4, 164)
  case object ExtendLowI16x8S extends VectorConvertop(VectorIShape.i32x4, 167)
  case object ExtendHighI16x8S extends VectorConvertop(VectorIShape.i32x4, 168)
  case object ExtendLowI16x8U extends VectorConvertop(VectorIShape.i32x4, 169)
  case object ExtendHighI16x8U extends VectorConvertop(VectorIShape.i32x4, 170)
  case object Shl extends IVectorShiftop(VectorIShape.i32x4, IShl, 171)
  case object ShrS extends IVectorShiftop(VectorIShape.i32x4, IShrS, 172)
  case object ShrU extends IVectorShiftop(VectorIShape.i32x4, IShrU, 173)
  case object Add extends IVectorBinop(VectorIShape.i32x4, IAdd, 174)
  case object Sub extends IVectorBinop(VectorIShape.i32x4, ISub, 177)
  case object Mul extends IVectorBinop(VectorIShape.i32x4, IMul, 181)
  case object MinS extends IVectorMinMaxop(VectorIShape.i32x4, IMinS, 182)
  case object MinU extends IVectorMinMaxop(VectorIShape.i32x4, IMinU, 183)
  case object MaxS extends IVectorMinMaxop(VectorIShape.i32x4, IMaxS, 184)
  case object MaxU extends IVectorMinMaxop(VectorIShape.i32x4, IMaxU, 185)
  case object DotI16x8S extends IVectorBinop(VectorIShape.i16x8, IDot, 186)
  case object ExtmulLowI16x8S extends IVectorBinop(VectorIShape.i32x4, IExtmulLowS, 188)
  case object ExtmulHighI16x8S extends IVectorBinop(VectorIShape.i32x4, IExtmulHighS, 189)
  case object ExtmulLowI16x8U extends IVectorBinop(VectorIShape.i32x4, IExtmulLowU, 190)
  case object ExtmulHighI16x8U extends IVectorBinop(VectorIShape.i32x4, IExtmulHighU, 191)
  case object TruncSatF32x4S extends VectorConvertop(VectorIShape.i32x4, 248)
  case object TruncSatF32x4U extends VectorConvertop(VectorIShape.i32x4, 249)
  case object TruncSatF64x2SZero extends VectorConvertop(VectorIShape.i32x4, 252)
  case object TruncSatF64x2UZero extends VectorConvertop(VectorIShape.i32x4, 253)
  case object RelaxedTruncF32x4S extends VectorInst(0x101)
  case object RelaxedTruncF32x4U extends VectorInst(0x102)
  case object RelaxedTruncF64x2SZero extends VectorInst(0x103)
  case object RelaxedTruncF64x2UZero extends VectorInst(0x104)
  case object RelaxedLaneselect extends VectorInst(0x10b)
  case object RelaxedDotI8x16I7x16AddS extends VectorInst(0x113)
}


object i64x2 {
  case class ExtractLane(lane: LaneIdx) extends VectorExtractLane(VectorIShape.i64x2, Extract, 29)
  case class ReplaceLane(lane: LaneIdx) extends VectorReplaceLane(VectorIShape.i64x2, 30)

  case object Splat extends VectorSplat(VectorIShape.i64x2, 18)
  case object Eq   extends IVectorRelop(VectorIShape.i64x2, IEq, 214)
  case object Ne   extends IVectorRelop(VectorIShape.i64x2, INe, 215)
  case object LtS  extends IVectorRelop(VectorIShape.i64x2, ILtS, 216)
  case object GtS  extends IVectorRelop(VectorIShape.i64x2, IGtS, 217)
  case object LeS  extends IVectorRelop(VectorIShape.i64x2, ILeS, 218)
  case object GeS  extends IVectorRelop(VectorIShape.i64x2, IGeS, 219)
  case object Abs extends IVectorUnop(VectorIShape.i64x2, IAbs, 192)
  case object Neg extends IVectorUnop(VectorIShape.i64x2, INeg, 193)
  case object AllTrue extends IVectorTestop(VectorIShape.i64x2, VecTestopType.AllTrue, 195)
  case object Bitmask extends VectorBitmask(VectorIShape.i64x2, 196)
  case object ExtendLowI32x4S extends VectorConvertop(VectorIShape.i64x2, 199)
  case object ExtendHighI32x4S extends VectorConvertop(VectorIShape.i64x2, 200)
  case object ExtendLowI32x4U extends VectorConvertop(VectorIShape.i64x2, 201)
  case object ExtendHighI32x4U extends VectorConvertop(VectorIShape.i64x2, 202)
  case object Shl extends IVectorShiftop(VectorIShape.i64x2, IShl, 203)
  case object ShrS extends IVectorShiftop(VectorIShape.i64x2, IShrS, 204)
  case object ShrU extends IVectorShiftop(VectorIShape.i64x2, IShrU, 205)
  case object Add extends IVectorBinop(VectorIShape.i64x2, IAdd, 206)
  case object Sub extends IVectorBinop(VectorIShape.i64x2, ISub, 209)
  case object Mul extends IVectorBinop(VectorIShape.i64x2, IMul, 213)
  case object ExtmulLowI32x4S extends IVectorBinop(VectorIShape.i64x2, IExtmulLowS, 220)
  case object ExtmulHighI32x4S extends IVectorBinop(VectorIShape.i64x2, IExtmulHighS, 221)
  case object ExtmulLowI32x4U extends IVectorBinop(VectorIShape.i64x2, IExtmulLowU, 222)
  case object ExtmulHighI32x4U extends IVectorBinop(VectorIShape.i64x2, IExtmulHighU, 223)
  case object RelaxedLaneselect extends VectorInst(0x10c)
}

object f32x4 {
  case class ExtractLane(lane: LaneIdx) extends VectorExtractLane(VectorFShape.f32x4, Extract, 31)
  case class ReplaceLane(lane: LaneIdx) extends VectorReplaceLane(VectorFShape.f32x4, 32)

  case object Splat extends VectorSplat(VectorFShape.f32x4, 19)
  case object Eq extends FVectorRelop(VectorFShape.f32x4, FEq, 65)
  case object Ne extends FVectorRelop(VectorFShape.f32x4, FNe, 66)
  case object Lt extends FVectorRelop(VectorFShape.f32x4, FLt, 67)
  case object Gt extends FVectorRelop(VectorFShape.f32x4, FGt, 68)
  case object Le extends FVectorRelop(VectorFShape.f32x4, FLe, 69)
  case object Ge extends FVectorRelop(VectorFShape.f32x4, FGe, 70)

  case object Ceil extends FVectorUnop(VectorFShape.f32x4, FCeil, 103)
  case object Floor extends FVectorUnop(VectorFShape.f32x4, FFloor, 104)
  case object Trunc extends FVectorUnop(VectorFShape.f32x4, FTrunc, 105)
  case object Nearest extends FVectorUnop(VectorFShape.f32x4, FNearest, 106)
  case object Abs extends FVectorUnop(VectorFShape.f32x4, FAbs, 224)
  case object Neg extends FVectorUnop(VectorFShape.f32x4, FNeg, 225)
  case object Sqrt extends FVectorUnop(VectorFShape.f32x4, FSqrt, 227)
  case object Add extends FVectorBinop(VectorFShape.f32x4, FAdd, 228)
  case object Sub extends FVectorBinop(VectorFShape.f32x4, FSub, 229)
  case object Mul extends FVectorBinop(VectorFShape.f32x4, FMul, 230)
  case object Div extends FVectorBinop(VectorFShape.f32x4, FDiv, 231)
  case object Min extends FVectorBinop(VectorFShape.f32x4, FMin, 232)
  case object Max extends FVectorBinop(VectorFShape.f32x4, FMax, 233)
  case object PMin extends FVectorBinop(VectorFShape.f32x4, FPMin, 234)
  case object PMax extends FVectorBinop(VectorFShape.f32x4, FPMax, 235)
  case object ConvertI32x4S extends VectorConvertop(VectorFShape.f32x4, 250)
  case object ConvertI32x4U extends VectorConvertop(VectorFShape.f32x4, 251)
  case object DemoteF64x2Zero extends VectorConvertop(VectorFShape.f32x4, 94)
  case object RelaxedMadd extends VectorInst(0x105)
  case object RelaxedNmadd extends VectorInst(0x106)
  case object RelaxedMin extends VectorInst(0x10d)
  case object RelaxedMax extends VectorInst(0x10e)
}

object f64x2 {
  case class ExtractLane(lane: LaneIdx) extends VectorExtractLane(VectorFShape.f64x2, Extract, 33)
  case class ReplaceLane(lane: LaneIdx) extends VectorReplaceLane(VectorFShape.f64x2, 34)

  case object Splat extends VectorSplat(VectorFShape.f64x2, 20)
  case object Eq extends FVectorRelop(VectorFShape.f64x2, FEq, 71)
  case object Ne extends FVectorRelop(VectorFShape.f64x2, FNe, 72)
  case object Lt extends FVectorRelop(VectorFShape.f64x2, FLt, 73)
  case object Gt extends FVectorRelop(VectorFShape.f64x2, FGt, 74)
  case object Le extends FVectorRelop(VectorFShape.f64x2, FLe, 75)
  case object Ge extends FVectorRelop(VectorFShape.f64x2, FGe, 76)

  case object Ceil extends FVectorUnop(VectorFShape.f64x2, FCeil, 116)
  case object Floor extends FVectorUnop(VectorFShape.f64x2, FFloor, 117)
  case object Trunc extends FVectorUnop(VectorFShape.f64x2, FTrunc, 122)
  case object Nearest extends FVectorUnop(VectorFShape.f64x2, FNearest, 148)
  case object Abs extends FVectorUnop(VectorFShape.f64x2, FAbs, 236)
  case object Neg extends FVectorUnop(VectorFShape.f64x2, FNeg, 237)
  case object Sqrt extends FVectorUnop(VectorFShape.f64x2, FSqrt, 239)
  case object Add extends FVectorBinop(VectorFShape.f64x2, FAdd, 240)
  case object Sub extends FVectorBinop(VectorFShape.f64x2, FSub, 241)
  case object Mul extends FVectorBinop(VectorFShape.f64x2, FMul, 242)
  case object Div extends FVectorBinop(VectorFShape.f64x2, FDiv, 243)
  case object Min extends FVectorBinop(VectorFShape.f64x2, FMin, 244)
  case object Max extends FVectorBinop(VectorFShape.f64x2, FMax, 245)
  case object PMin extends FVectorBinop(VectorFShape.f64x2, FPMin, 246)
  case object PMax extends FVectorBinop(VectorFShape.f64x2, FPMax, 247)
  case object ConvertLowI32x4S extends VectorConvertop(VectorFShape.f64x2, 254)
  case object ConvertLowI32x4U extends VectorConvertop(VectorFShape.f64x2, 255)
  case object PromoteLowF32x4 extends VectorConvertop(VectorFShape.f64x2, 95)
  case object RelaxedMadd extends VectorInst(0x107)
  case object RelaxedNmadd extends VectorInst(0x108)
  case object RelaxedMin extends VectorInst(0x10f)
  case object RelaxedMax extends VectorInst(0x110)
}

case object Drop extends Inst(OpCode.Drop)
case object Select extends Inst(OpCode.Select)
case class SelectReturns(results: Vector[ValType]) extends Inst(OpCode.SelectReturns)

case class LocalGet(idx: LocalIdx) extends VarInst(OpCode.LocalGet)
case class LocalSet(idx: LocalIdx) extends VarInst(OpCode.LocalSet)
case class LocalTee(idx: LocalIdx) extends VarInst(OpCode.LocalTee)
case class GlobalGet(idx: LocalIdx) extends VarInst(OpCode.GlobalGet)
case class GlobalSet(idx: LocalIdx) extends VarInst(OpCode.GlobalSet)

case object MemorySize extends Inst(OpCode.MemorySize)
case object MemoryGrow extends Inst(OpCode.MemoryGrow)
case object MemoryFill extends MemoryMiscOp(0x0a)
case object MemoryCopy extends MemoryMiscOp(0x0b)
case class MemoryInit(idx: DataIdx) extends MemoryMiscOp(0x08)
case class DataDrop(idx: DataIdx) extends MemoryMiscOp(0x09)

case object Nop extends Inst(OpCode.Nop)
case object Unreachable extends Inst(OpCode.Unreachable)
case class Block(tpe: BlockType, instr: Vector[Inst]) extends Inst(OpCode.Block)
case class Loop(tpe: BlockType, instr: Vector[Inst]) extends Inst(OpCode.Loop)
case class If(tpe: BlockType, thenInstr: Vector[Inst], elseInstr: Vector[Inst]) extends Inst(OpCode.If)
case class Br(lbl: LabelIdx) extends Inst(OpCode.Br)
case class BrIf(lbl: LabelIdx) extends Inst(OpCode.BrIf)
case class BrTable(table: Vector[LabelIdx], lbl: LabelIdx) extends Inst(OpCode.BrTable)
case object Return extends Inst(OpCode.Return)
case class Call(funcidx: FuncIdx) extends Inst(OpCode.Call)
case class CallIndirect(tableIdx: TableIdx, typeIdx: TypeIdx) extends Inst(OpCode.CallIndirect)
case class ReturnCall(funcidx: FuncIdx) extends Inst(OpCode.ReturnCall)
case class ReturnCallIndirect(tableIdx: TableIdx, typeIdx: TypeIdx) extends Inst(OpCode.ReturnCallIndirect)
case class ReturnCallRef(typeIdx: TypeIdx) extends Inst(OpCode.ReturnCallRef)




case class TableGet(idx: TableIdx) extends TableInst(OpCode.TableGet)
case class TableSet(idx: TableIdx) extends TableInst(OpCode.TableSet)
case class TableInit(idx: ElemIdx, idx2: TableIdx) extends TableMiscOp(0x0c)
case class ElemDrop(idx: ElemIdx) extends TableMiscOp(0x0d)
case class TableCopy(idx: TableIdx, idx2: TableIdx) extends TableMiscOp(0x0e)
case class TableGrow(idx: TableIdx) extends TableMiscOp(0x0f)
case class TableSize(idx: TableIdx) extends TableMiscOp(0x10)
case class TableFill(idx: TableIdx) extends TableMiscOp(0x11)

case class RefNull(t: ReferenceType) extends ReferenceInst(OpCode.RefNull)
case object RefIsNull extends ReferenceInst(OpCode.RefIsNull)
case class RefFunc(x: FuncIdx) extends ReferenceInst(OpCode.RefFunc)
case class RefExtern(x: FuncIdx) extends ReferenceInst(OpCode.RefExtern)