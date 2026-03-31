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
package text
package unresolved

import swam.syntax.{VectorFShape, VectorHalfType, VectorIShape, VectorMemoryShape, VectorShape, VectorSigned, VectorSplatShape, VectorZeroShape}

sealed trait Inst {
  val pos: Int
}

sealed abstract class Unop(val tpe: ValType) extends Inst
object Unop {
  def unapply(unop: Unop): Option[ValType] =
    Some(unop.tpe)
}

sealed abstract class VectorUnop(val shape: VectorShape) extends ShapedVectorInst
object VectorUnop {
  def unapply(vectorUnop: VectorUnop): Option[VectorShape] =
    Some(vectorUnop.shape)
}

sealed abstract class Binop(val tpe: ValType) extends Inst
object Binop {
  def unapply(binop: Binop): Option[ValType] =
    Some(binop.tpe)
}

sealed abstract class VectorBinop(val shape: VectorShape) extends ShapedVectorInst
object VectorBinop {
  def unapply(vectorBinop: VectorBinop): Option[VectorShape] =
    Some(vectorBinop.shape)
}

sealed abstract class Testop(val tpe: ValType) extends Inst
object Testop {
  def unapply(testop: Testop): Option[ValType] =
    Some(testop.tpe)
}

sealed abstract class VectorTestop(val shape: VectorShape) extends ShapedVectorInst

sealed abstract class Relop(val tpe: ValType) extends Inst
object Relop {
  def unapply(relop: Relop): Option[ValType] =
    Some(relop.tpe)
}

sealed abstract class VectorRelop(val shape: VectorShape) extends ShapedVectorInst

sealed abstract class Convertop(val from: ValType, val to: ValType) extends Inst
object Convertop {
  def unapply(op: Convertop): Option[(ValType, ValType)] =
    Some(op.from -> op.to)
}

sealed abstract class Miscop(val index: Byte) extends Inst
object Miscop {
  def unapply(op: Miscop): Option[Byte] =
    Some(op.index)
}

sealed abstract class SatConvertop(val from: ValType, val to: ValType, index: Byte) extends Miscop(index)
object SatConvertop {
  def unapply(op: SatConvertop): Option[(ValType, ValType)] =
    Some(op.from -> op.to)
}

sealed abstract class VVectorTernop extends Inst

sealed abstract class VVectorTestop extends VectorTestop(VectorShape.v128)

sealed abstract class VVectorUnop() extends VectorUnop(VectorShape.v128)

sealed abstract class VVectorBinop() extends VectorBinop(VectorShape.v128)

sealed abstract class IVectorMinMaxop(val shape: VectorIShape) extends ShapedVectorInst

sealed abstract class IVectorShiftop(val shape: VectorIShape) extends ShapedVectorInst

sealed abstract class IUnop(tpe: ValType) extends Unop(tpe)

sealed abstract class IVectorUnop(shape: VectorIShape) extends VectorUnop(shape)

sealed abstract class IBinop(tpe: ValType) extends Binop(tpe)

sealed abstract class IVectorBinop(shape: VectorIShape) extends VectorBinop(shape)

sealed abstract class IVectorSatBinop(shape: VectorIShape) extends VectorBinop(shape)

sealed abstract class ITestop(tpe: ValType) extends Testop(tpe)

sealed abstract class IVectorTestop(shape: VectorIShape) extends VectorTestop(shape)

sealed abstract class IRelop(tpe: ValType) extends Relop(tpe)

sealed abstract class IVectorRelop(shape: VectorIShape) extends VectorRelop(shape)

sealed abstract class FUnop(tpe: ValType) extends Unop(tpe)

sealed abstract class FVectorUnop(shape: VectorFShape) extends VectorUnop(shape)

sealed abstract class FBinop(tpe: ValType) extends Binop(tpe)

sealed abstract class FVectorBinop(shape: VectorFShape) extends VectorBinop(shape)

sealed abstract class FRelop(tpe: ValType) extends Relop(tpe)

sealed abstract class FVectorRelop(shape: VectorFShape) extends VectorRelop(shape)

sealed trait ShapedVectorInst extends Inst {
  val shape: VectorShape
}

object ShapedVectorInst {
  def unapply(inst: ShapedVectorInst): Option[VectorShape] =
    Some(inst.shape)
}

sealed trait MemoryInst extends Inst {
  val offset: Int
  val align: Int
}

object MemoryInst {
  def unapply(inst: MemoryInst): Option[(Int, Int)] =
    Some(inst.align -> inst.offset)
}

sealed abstract class LoadInst(val tpe: ValType) extends MemoryInst
object Load {
  def unapply(op: LoadInst): Option[(ValType, Int, Int)] =
    Some((op.tpe, op.align, op.offset))
}

sealed abstract class LoadNInst(val tpe: ValType, val n: Int) extends MemoryInst
object LoadN {
  def unapply(op: LoadNInst): Option[(ValType, Int, Int, Int)] =
    Some((op.tpe, op.n, op.align, op.offset))
}

sealed abstract class StoreInst(val tpe: ValType) extends MemoryInst
object Store {
  def unapply(op: StoreInst): Option[(ValType, Int, Int)] =
    Some((op.tpe, op.align, op.offset))
}

sealed abstract class StoreNInst(val tpe: ValType, val n: Int) extends MemoryInst
object StoreN {
  def unapply(op: StoreNInst): Option[(ValType, Int, Int, Int)] =
    Some((op.tpe, op.n, op.align, op.offset))
}

object i32 {

  case class Const(v: Int)(val pos: Int) extends Inst

  case class Clz()(val pos: Int) extends IUnop(NumType.I32)
  case class Ctz()(val pos: Int) extends IUnop(NumType.I32)
  case class Popcnt()(val pos: Int) extends IUnop(NumType.I32)
  case class Extend8S()(val pos: Int) extends IUnop(NumType.I32)
  case class Extend16S()(val pos: Int) extends IUnop(NumType.I32)

  case class Add()(val pos: Int) extends IBinop(NumType.I32)
  case class Sub()(val pos: Int) extends IBinop(NumType.I32)
  case class Mul()(val pos: Int) extends IBinop(NumType.I32)
  case class DivS()(val pos: Int) extends IBinop(NumType.I32)
  case class DivU()(val pos: Int) extends IBinop(NumType.I32)
  case class RemS()(val pos: Int) extends IBinop(NumType.I32)
  case class RemU()(val pos: Int) extends IBinop(NumType.I32)
  case class And()(val pos: Int) extends IBinop(NumType.I32)
  case class Or()(val pos: Int) extends IBinop(NumType.I32)
  case class Xor()(val pos: Int) extends IBinop(NumType.I32)
  case class Shl()(val pos: Int) extends IBinop(NumType.I32)
  case class ShrS()(val pos: Int) extends IBinop(NumType.I32)
  case class ShrU()(val pos: Int) extends IBinop(NumType.I32)
  case class Rotl()(val pos: Int) extends IBinop(NumType.I32)
  case class Rotr()(val pos: Int) extends IBinop(NumType.I32)

  case class Eqz()(val pos: Int) extends ITestop(NumType.I32)

  case class Eq()(val pos: Int) extends IRelop(NumType.I32)
  case class Ne()(val pos: Int) extends IRelop(NumType.I32)
  case class LtS()(val pos: Int) extends IRelop(NumType.I32)
  case class LtU()(val pos: Int) extends IRelop(NumType.I32)
  case class GtS()(val pos: Int) extends IRelop(NumType.I32)
  case class GtU()(val pos: Int) extends IRelop(NumType.I32)
  case class LeS()(val pos: Int) extends IRelop(NumType.I32)
  case class LeU()(val pos: Int) extends IRelop(NumType.I32)
  case class GeS()(val pos: Int) extends IRelop(NumType.I32)
  case class GeU()(val pos: Int) extends IRelop(NumType.I32)

  case class WrapI64()(val pos: Int) extends Convertop(NumType.I64, NumType.I32)

  case class TruncSF32()(val pos: Int) extends Convertop(NumType.F32, NumType.I32)
  case class TruncUF32()(val pos: Int) extends Convertop(NumType.F32, NumType.I32)
  case class TruncSF64()(val pos: Int) extends Convertop(NumType.F64, NumType.I32)
  case class TruncUF64()(val pos: Int) extends Convertop(NumType.F64, NumType.I32)

  case class TruncSatSF32()(val pos: Int) extends SatConvertop(NumType.F32, NumType.I32, 0x00)
  case class TruncSatUF32()(val pos: Int) extends SatConvertop(NumType.F32, NumType.I32, 0x01)
  case class TruncSatSF64()(val pos: Int) extends SatConvertop(NumType.F64, NumType.I32, 0x02)
  case class TruncSatUF64()(val pos: Int) extends SatConvertop(NumType.F64, NumType.I32, 0x03)

  case class ReinterpretF32()(val pos: Int) extends Convertop(NumType.F32, NumType.I32)

  case class Load(align: Int, offset: Int)(val pos: Int) extends LoadInst(NumType.I32)
  case class Store(align: Int, offset: Int)(val pos: Int) extends StoreInst(NumType.I32)

  case class Load8S(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I32, 8)
  case class Load8U(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I32, 8)
  case class Load16S(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I32, 16)
  case class Load16U(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I32, 16)

  case class Store8(align: Int, offset: Int)(val pos: Int) extends StoreNInst(NumType.I32, 8)
  case class Store16(align: Int, offset: Int)(val pos: Int) extends StoreNInst(NumType.I32, 16)

}

object i64 {

  case class Const(v: Long)(val pos: Int) extends Inst

  case class Clz()(val pos: Int) extends IUnop(NumType.I64)
  case class Ctz()(val pos: Int) extends IUnop(NumType.I64)
  case class Popcnt()(val pos: Int) extends IUnop(NumType.I64)
  case class Extend8S()(val pos: Int) extends IUnop(NumType.I64)
  case class Extend16S()(val pos: Int) extends IUnop(NumType.I64)
  case class Extend32S()(val pos: Int) extends IUnop(NumType.I64)

  case class Add()(val pos: Int) extends IBinop(NumType.I64)
  case class Sub()(val pos: Int) extends IBinop(NumType.I64)
  case class Mul()(val pos: Int) extends IBinop(NumType.I64)
  case class DivS()(val pos: Int) extends IBinop(NumType.I64)
  case class DivU()(val pos: Int) extends IBinop(NumType.I64)
  case class RemS()(val pos: Int) extends IBinop(NumType.I64)
  case class RemU()(val pos: Int) extends IBinop(NumType.I64)
  case class And()(val pos: Int) extends IBinop(NumType.I64)
  case class Or()(val pos: Int) extends IBinop(NumType.I64)
  case class Xor()(val pos: Int) extends IBinop(NumType.I64)
  case class Shl()(val pos: Int) extends IBinop(NumType.I64)
  case class ShrS()(val pos: Int) extends IBinop(NumType.I64)
  case class ShrU()(val pos: Int) extends IBinop(NumType.I64)
  case class Rotl()(val pos: Int) extends IBinop(NumType.I64)
  case class Rotr()(val pos: Int) extends IBinop(NumType.I64)

  case class Eqz()(val pos: Int) extends ITestop(NumType.I64)

  case class Eq()(val pos: Int) extends IRelop(NumType.I64)
  case class Ne()(val pos: Int) extends IRelop(NumType.I64)
  case class LtS()(val pos: Int) extends IRelop(NumType.I64)
  case class LtU()(val pos: Int) extends IRelop(NumType.I64)
  case class GtS()(val pos: Int) extends IRelop(NumType.I64)
  case class GtU()(val pos: Int) extends IRelop(NumType.I64)
  case class LeS()(val pos: Int) extends IRelop(NumType.I64)
  case class LeU()(val pos: Int) extends IRelop(NumType.I64)
  case class GeS()(val pos: Int) extends IRelop(NumType.I64)
  case class GeU()(val pos: Int) extends IRelop(NumType.I64)

  case class ExtendSI32()(val pos: Int) extends Convertop(NumType.I32, NumType.I64)
  case class ExtendUI32()(val pos: Int) extends Convertop(NumType.I32, NumType.I64)

  case class TruncSF32()(val pos: Int) extends Convertop(NumType.F32, NumType.I64)
  case class TruncUF32()(val pos: Int) extends Convertop(NumType.F32, NumType.I64)
  case class TruncSF64()(val pos: Int) extends Convertop(NumType.F64, NumType.I64)
  case class TruncUF64()(val pos: Int) extends Convertop(NumType.F64, NumType.I64)

  case class TruncSatSF32()(val pos: Int) extends SatConvertop(NumType.F32, NumType.I64, 0x04)
  case class TruncSatUF32()(val pos: Int) extends SatConvertop(NumType.F32, NumType.I64, 0x05)
  case class TruncSatSF64()(val pos: Int) extends SatConvertop(NumType.F64, NumType.I64, 0x06)
  case class TruncSatUF64()(val pos: Int) extends SatConvertop(NumType.F64, NumType.I64, 0x07)

  case class ReinterpretF64()(val pos: Int) extends Convertop(NumType.F64, NumType.I64)

  case class Load(align: Int, offset: Int)(val pos: Int) extends LoadInst(NumType.I64)
  case class Store(align: Int, offset: Int)(val pos: Int) extends StoreInst(NumType.I64)

  case class Load8S(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I64, 8)
  case class Load8U(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I64, 8)
  case class Load16S(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I64, 16)
  case class Load16U(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I64, 16)
  case class Load32S(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I64, 32)
  case class Load32U(align: Int, offset: Int)(val pos: Int) extends LoadNInst(NumType.I64, 32)

  case class Store8(align: Int, offset: Int)(val pos: Int) extends StoreNInst(NumType.I64, 8)
  case class Store16(align: Int, offset: Int)(val pos: Int) extends StoreNInst(NumType.I64, 16)
  case class Store32(align: Int, offset: Int)(val pos: Int) extends StoreNInst(NumType.I64, 32)

}

object f32 {

  case class Const(v: Float)(val pos: Int) extends Inst

  case class Abs()(val pos: Int) extends FUnop(NumType.F32)
  case class Neg()(val pos: Int) extends FUnop(NumType.F32)
  case class Sqrt()(val pos: Int) extends FUnop(NumType.F32)
  case class Ceil()(val pos: Int) extends FUnop(NumType.F32)
  case class Floor()(val pos: Int) extends FUnop(NumType.F32)
  case class Trunc()(val pos: Int) extends FUnop(NumType.F32)
  case class Nearest()(val pos: Int) extends FUnop(NumType.F32)

  case class Add()(val pos: Int) extends FBinop(NumType.F32)
  case class Sub()(val pos: Int) extends FBinop(NumType.F32)
  case class Mul()(val pos: Int) extends FBinop(NumType.F32)
  case class Div()(val pos: Int) extends FBinop(NumType.F32)
  case class Min()(val pos: Int) extends FBinop(NumType.F32)
  case class Max()(val pos: Int) extends FBinop(NumType.F32)
  case class Copysign()(val pos: Int) extends FBinop(NumType.F32)

  case class Eq()(val pos: Int) extends FRelop(NumType.F32)
  case class Ne()(val pos: Int) extends FRelop(NumType.F32)
  case class Lt()(val pos: Int) extends FRelop(NumType.F32)
  case class Gt()(val pos: Int) extends FRelop(NumType.F32)
  case class Le()(val pos: Int) extends FRelop(NumType.F32)
  case class Ge()(val pos: Int) extends FRelop(NumType.F32)

  case class DemoteF64()(val pos: Int) extends Convertop(NumType.F64, NumType.F32)

  case class ConvertSI32()(val pos: Int) extends Convertop(NumType.I32, NumType.F32)
  case class ConvertUI32()(val pos: Int) extends Convertop(NumType.I32, NumType.F32)
  case class ConvertSI64()(val pos: Int) extends Convertop(NumType.I64, NumType.F32)
  case class ConvertUI64()(val pos: Int) extends Convertop(NumType.I64, NumType.F32)

  case class ReinterpretI32()(val pos: Int) extends Convertop(NumType.I32, NumType.F32)

  case class Load(align: Int, offset: Int)(val pos: Int) extends LoadInst(NumType.I32)
  case class Store(align: Int, offset: Int)(val pos: Int) extends MemoryInst

}

object f64 {

  case class Const(v: Double)(val pos: Int) extends Inst

  case class Abs()(val pos: Int) extends FUnop(NumType.F64)
  case class Neg()(val pos: Int) extends FUnop(NumType.F64)
  case class Sqrt()(val pos: Int) extends FUnop(NumType.F64)
  case class Ceil()(val pos: Int) extends FUnop(NumType.F64)
  case class Floor()(val pos: Int) extends FUnop(NumType.F64)
  case class Trunc()(val pos: Int) extends FUnop(NumType.F64)
  case class Nearest()(val pos: Int) extends FUnop(NumType.F64)

  case class Add()(val pos: Int) extends FBinop(NumType.F64)
  case class Sub()(val pos: Int) extends FBinop(NumType.F64)
  case class Mul()(val pos: Int) extends FBinop(NumType.F64)
  case class Div()(val pos: Int) extends FBinop(NumType.F64)
  case class Min()(val pos: Int) extends FBinop(NumType.F64)
  case class Max()(val pos: Int) extends FBinop(NumType.F64)
  case class Copysign()(val pos: Int) extends FBinop(NumType.F64)

  case class Eq()(val pos: Int) extends FRelop(NumType.F64)
  case class Ne()(val pos: Int) extends FRelop(NumType.F64)
  case class Lt()(val pos: Int) extends FRelop(NumType.F64)
  case class Gt()(val pos: Int) extends FRelop(NumType.F64)
  case class Le()(val pos: Int) extends FRelop(NumType.F64)
  case class Ge()(val pos: Int) extends FRelop(NumType.F64)

  case class PromoteF32()(val pos: Int) extends Convertop(NumType.F32, NumType.F64)

  case class ConvertSI32()(val pos: Int) extends Convertop(NumType.I32, NumType.F64)
  case class ConvertUI32()(val pos: Int) extends Convertop(NumType.I32, NumType.F64)
  case class ConvertSI64()(val pos: Int) extends Convertop(NumType.I64, NumType.F64)
  case class ConvertUI64()(val pos: Int) extends Convertop(NumType.I64, NumType.F64)

  case class ReinterpretI64()(val pos: Int) extends Convertop(NumType.I64, NumType.F64)

  case class Load(align: Int, offset: Int)(val pos: Int) extends LoadInst(NumType.I32)
  case class Store(align: Int, offset: Int)(val pos: Int) extends MemoryInst

}

object v128 {
  case class Const(bytes: Array[Byte], shape: VectorShape)(val pos: Int) extends ShapedVectorInst
  case class Shuffle(idx: Vector[LaneIdx], shape: VectorShape)(val pos: Int) extends ShapedVectorInst
  case class Swizzle(shape: VectorShape)(val pos: Int) extends ShapedVectorInst
  case class Splat(shape: VectorShape)(val pos: Int) extends ShapedVectorInst

  case class ExtractLane(idx: LaneIdx, shape: VectorShape)(val pos: Int) extends ShapedVectorInst
  case class ExtractLaneSign(idx: LaneIdx, shape: VectorShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class ReplaceLane(idx: LaneIdx, shape: VectorShape)(val pos: Int) extends ShapedVectorInst

  case class PopCnt(shape: VectorIShape)(val pos: Int) extends ShapedVectorInst
  case class Q15MulrSatS(shape: VectorIShape)(val pos: Int) extends ShapedVectorInst
  case class Dot(shape: VectorIShape, targetShape: VectorIShape)(val pos: Int) extends ShapedVectorInst

  case class Bitmask(shape: VectorIShape)(val pos: Int) extends ShapedVectorInst

  case class Narrow(shape: VectorIShape, targetShape: VectorIShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class Extend(shape: VectorIShape, targetShape: VectorIShape, half: VectorHalfType, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst

  case class AvgrU(shape: VectorIShape)(val pos: Int) extends ShapedVectorInst
  case class ExtMul(shape: VectorIShape, targetShape: VectorIShape, half: VectorHalfType, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class ExtAddPairwise(shape: VectorIShape, targetShape: VectorIShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst

  case class TruncSat(shape: VectorIShape, targetShape: VectorFShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class TruncSatZero(shape: VectorIShape, targetShape: VectorFShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst

  case class Convert(shape: VectorFShape, targetShape: VectorIShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class ConvertLow(shape: VectorFShape, targetShape: VectorIShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class DemoteZero(shape: VectorFShape, targetShape: VectorFShape)(val pos: Int) extends ShapedVectorInst
  case class PromoteLow(shape: VectorFShape, targetShape: VectorFShape)(val pos: Int) extends ShapedVectorInst

  case class Load(align: Int, offset: Int)(val pos: Int) extends Inst
  case class LoadShape(align: Int, offset: Int, shape: VectorMemoryShape)(val pos: Int) extends Inst
  case class LoadSplat(align: Int, offset: Int, shape: VectorSplatShape)(val pos: Int) extends Inst
  case class LoadZero(align: Int, offset: Int, shape: VectorZeroShape)(val pos: Int) extends Inst
  case class LoadLane(align: Int, offset: Int, laneIdx: LaneIdx, laneWidth: Int)(val pos: Int) extends Inst
  case class Store(align: Int, offset: Int)(val pos: Int) extends Inst
  case class StoreLane(align: Int, offset: Int, laneIdx: LaneIdx, laneWidth: Int)(val pos: Int) extends Inst

  case class Not()(val pos: Int) extends VVectorUnop()
  case class And()(val pos: Int) extends VVectorBinop()
  case class AndNot()(val pos: Int) extends VVectorBinop()
  case class Or()(val pos: Int) extends VVectorBinop()
  case class Xor()(val pos: Int) extends VVectorBinop()
  case class BitSelect()(val pos: Int) extends VVectorTernop()
  case class AnyTrue()(val pos: Int) extends VVectorTestop()
  case class AllTrue(s: VectorIShape)(val pos: Int) extends IVectorTestop(s)
  case class IEq(s: VectorIShape)(val pos: Int) extends IVectorRelop(s)
  case class INe(s: VectorIShape)(val pos: Int) extends IVectorRelop(s)
  case class ILt(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorRelop(s)
  case class IGt(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorRelop(s)
  case class ILe(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorRelop(s)
  case class IGe(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorRelop(s)

  case class IAbs(s: VectorIShape)(val pos: Int) extends IVectorUnop(s)
  case class INeg(s: VectorIShape)(val pos: Int) extends IVectorUnop(s)

  case class IAdd(s: VectorIShape)(val pos: Int) extends IVectorBinop(s)
  case class ISub(s: VectorIShape)(val pos: Int) extends IVectorBinop(s)
  case class IMul(shape: VectorIShape)(val pos: Int) extends ShapedVectorInst

  case class IMin(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorMinMaxop(s)
  case class IMax(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorMinMaxop(s)

  case class IAddSat(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorSatBinop(s)
  case class ISubSat(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorSatBinop(s)

  case class IShl(s: VectorIShape)(val pos: Int) extends IVectorShiftop(s)
  case class IShr(s: VectorIShape, signed: VectorSigned)(val pos: Int) extends IVectorShiftop(s)

  case class FEq(s: VectorFShape)(val pos: Int) extends FVectorRelop(s)
  case class FNe(s: VectorFShape)(val pos: Int) extends FVectorRelop(s)
  case class FLt(s: VectorFShape)(val pos: Int) extends FVectorRelop(s)
  case class FGt(s: VectorFShape)(val pos: Int) extends FVectorRelop(s)
  case class FLe(s: VectorFShape)(val pos: Int) extends FVectorRelop(s)
  case class FGe(s: VectorFShape)(val pos: Int) extends FVectorRelop(s)

  case class FAbs(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)
  case class FNeg(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)
  case class FSqrt(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)
  case class FCeil(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)
  case class FFloor(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)
  case class FTrunc(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)
  case class FNearest(s: VectorFShape)(val pos: Int) extends FVectorUnop(s)

  case class FAdd(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class FSub(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class FMul(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class FDiv(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class FMin(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class FMax(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class PMin(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)
  case class PMax(s: VectorFShape)(val pos: Int) extends FVectorBinop(s)

  // Relaxed SIMD instructions
  case class RelaxedSwizzle()(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = VectorIShape.i8x16 }
  case class RelaxedTrunc(shape: VectorIShape, targetShape: VectorFShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class RelaxedTruncZero(shape: VectorIShape, targetShape: VectorFShape, signed: VectorSigned)(val pos: Int) extends ShapedVectorInst
  case class RelaxedMadd(s: VectorFShape)(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = s }
  case class RelaxedNmadd(s: VectorFShape)(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = s }
  case class RelaxedLaneselect(s: VectorIShape)(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = s }
  case class RelaxedMin(s: VectorFShape)(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = s }
  case class RelaxedMax(s: VectorFShape)(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = s }
  case class RelaxedQ15MulrS()(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = VectorIShape.i16x8 }
  case class RelaxedDotI8x16I7x16S()(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = VectorIShape.i16x8 }
  case class RelaxedDotI8x16I7x16AddS()(val pos: Int) extends ShapedVectorInst { val shape: VectorShape = VectorIShape.i32x4 }
}


case class Drop()(val pos: Int) extends Inst
case class Select(results: Vector[ValType])(val pos: Int) extends Inst

case class LocalGet(idx: Index)(val pos: Int) extends Inst
case class LocalSet(idx: Index)(val pos: Int) extends Inst
case class LocalTee(idx: Index)(val pos: Int) extends Inst
case class GlobalGet(idx: Index)(val pos: Int) extends Inst
case class GlobalSet(idx: Index)(val pos: Int) extends Inst

case class TableGet(idx: Index)(val pos: Int) extends Inst
case class TableSet(idx: Index)(val pos: Int) extends Inst
case class TableSize(idx: Index)(val pos: Int) extends Inst
case class TableGrow(idx: Index)(val pos: Int) extends Inst
case class TableFill(idx: Index)(val pos: Int) extends Inst
case class TableCopy(idx1: Index, idx2: Index)(val pos: Int) extends Inst
case class TableInit(idx1: Index, idx2: Index)(val pos: Int) extends Inst
case class ElemDrop(idx: Index)(val pos: Int) extends Inst

case class RefNull(t: ReferenceType)(val pos: Int) extends Inst
case class RefIsNull()(val pos: Int) extends Inst
case class RefFunc(x: Index)(val pos: Int) extends Inst
case class RefExtern(x: Index)(val pos: Int) extends Inst

case class MemorySize()(val pos: Int) extends Inst
case class MemoryGrow()(val pos: Int) extends Inst
case class MemoryFill()(val pos: Int) extends Inst
case class MemoryCopy()(val pos: Int) extends Inst
case class MemoryInit(idx: Index)(val pos: Int) extends Inst
case class DataDrop(idx: Index)(val pos: Int) extends Inst

case class Nop()(val pos: Int) extends Inst
case class Unreachable()(val pos: Int) extends Inst
case class Block(label: Id, tpe: TypeUse, instr: Seq[Inst], endlabel: Id)(val pos: Int) extends Inst
case class Loop(label: Id, tpe: TypeUse, instr: Seq[Inst], endlabel: Id)(val pos: Int) extends Inst
case class If(label: Id, tpe: TypeUse, thenInstr: Seq[Inst], elselabel: Id, elseInstr: Seq[Inst], endlabel: Id)(
    val pos: Int)
    extends Inst
case class Br(lbl: Index)(val pos: Int) extends Inst
case class BrIf(lbl: Index)(val pos: Int) extends Inst
case class BrTable(table: Vector[Index], lbl: Index)(val pos: Int) extends Inst
case class Return()(val pos: Int) extends Inst
case class Call(funcidx: Index)(val pos: Int) extends Inst
case class CallIndirect(tableIdx: Index, typeuse: TypeUse)(val pos: Int) extends Inst
case class ReturnCall(funcidx: Index)(val pos: Int) extends Inst
case class ReturnCallIndirect(tableIdx: Index, typeuse: TypeUse)(val pos: Int) extends Inst
case class ReturnCallRef(typeidx: Index)(val pos: Int) extends Inst

case class TypeUse(tpe: Option[Index], params: Vector[Param], results: Vector[ValType])

sealed trait CatchClause {
  def lbl: Index
  def pos: Int
}
object CatchClause {
  case class Catch(tag: Index, lbl: Index)(val pos: Int) extends CatchClause
  case class CatchRef(tag: Index, lbl: Index)(val pos: Int) extends CatchClause
  case class CatchAll(lbl: Index)(val pos: Int) extends CatchClause
  case class CatchAllRef(lbl: Index)(val pos: Int) extends CatchClause
}

case class TryTable(label: Id, tpe: TypeUse, catches: Vector[CatchClause], instr: Seq[Inst], endlabel: Id)(val pos: Int) extends Inst
case class Throw(tag: Index)(val pos: Int) extends Inst
case class ThrowRef()(val pos: Int) extends Inst
