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
package binary

import syntax._
import scodec._
import scodec.bits._
import scodec.codecs._
import scodec.codecs.literals._

import scala.annotation.switch

trait InstCodec extends TypeCodec {

  private val end: Codec[Unit] =
    hex"0b"

  private val block: Codec[(BlockType, Vector[Inst])] =
    blockType ~ lazily(expr)

  private val ifThenElse: Codec[BlockType ~ Vector[Inst] ~ Vector[Inst]] =
    "if" | lazily(
      ("return type" | blockType) ~ ("then" | instructions) ~ withDefaultValue(
        optional(recover(hex"05"), "else" | instructions),
        Vector.empty
      ) <~ end
    )

  private val catchClause: Codec[CatchClause] =
    discriminated[CatchClause]
      .by(byte)
      .typecase(0x00, (varuint32 :: varuint32).as[CatchClause.Catch])
      .typecase(0x01, (varuint32 :: varuint32).as[CatchClause.CatchRef])
      .typecase(0x02, varuint32.as[CatchClause.CatchAll])
      .typecase(0x03, varuint32.as[CatchClause.CatchAllRef])


  private val tryTable: Codec[BlockType ~ Vector[CatchClause] ~ Vector[Inst]] =
    blockType ~ vectorOfN(varuint32, catchClause) ~ instructions <~ end

  private val brtable: Codec[Vector[LabelIdx] ~ LabelIdx] =
    vectorOfN(varuint32, varuint32) ~ varuint32

  private val callindirect: Codec[(TypeIdx, TableIdx)] =
    varuint32 ~ varuint32

  private val memarg: Codec[(Int, Int)] =
    varuint32 ~ varuint32

  private val vectorInst: Codec[VectorInst] =
    discriminated[VectorInst]
      .by(varuint32)
      .typecase(0, (varuint32 :: varuint32).as[v128.Load])
      .typecase(1, (varuint32 :: varuint32).as[v128.Load8x8S])
      .typecase(2, (varuint32 :: varuint32).as[v128.Load8x8U])
      .typecase(3, (varuint32 :: varuint32).as[v128.Load16x4S])
      .typecase(4, (varuint32 :: varuint32).as[v128.Load16x4U])
      .typecase(5, (varuint32 :: varuint32).as[v128.Load32x2S])
      .typecase(6, (varuint32 :: varuint32).as[v128.Load32x2U])
      .typecase(7, (varuint32 :: varuint32).as[v128.Load8Splat])
      .typecase(8, (varuint32 :: varuint32).as[v128.Load16Splat])
      .typecase(9, (varuint32 :: varuint32).as[v128.Load32Splat])
      .typecase(10, (varuint32 :: varuint32).as[v128.Load64Splat])
      .typecase(92, (varuint32 :: varuint32).as[v128.Load32Zero])
      .typecase(93, (varuint32 :: varuint32).as[v128.Load64Zero])
      .typecase(11, (varuint32 :: varuint32).as[v128.Store])
      .typecase(84, (varuint32 :: varuint32 :: byte).as[v128.Load8Lane])
      .typecase(85, (varuint32 :: varuint32 :: byte).as[v128.Load16Lane])
      .typecase(86, (varuint32 :: varuint32 :: byte).as[v128.Load32Lane])
      .typecase(87, (varuint32 :: varuint32 :: byte).as[v128.Load64Lane])
      .typecase(88, (varuint32 :: varuint32 :: byte).as[v128.Store8Lane])
      .typecase(89, (varuint32 :: varuint32 :: byte).as[v128.Store16Lane])
      .typecase(90, (varuint32 :: varuint32 :: byte).as[v128.Store32Lane])
      .typecase(91, (varuint32 :: varuint32 :: byte).as[v128.Store64Lane])
      .typecase(12, vectorOfN(provide(16), byte).xmap[Array[Byte]](_.reverse.toArray, _.toVector.reverse).as[v128.Const])
      .typecase(13, (vectorOfN(provide(16), byte)).as[i8x16.Shuffle])
      .typecase(77, provide(v128.Not))
      .typecase(78, provide(v128.And))
      .typecase(79, provide(v128.AndNot))
      .typecase(80, provide(v128.Or))
      .typecase(81, provide(v128.Xor))
      .typecase(82, provide(v128.BitSelect))
      .typecase(83, provide(v128.AnyTrue))
      // i8x16
      .typecase(14, provide(i8x16.Swizzle))
      .typecase(15, provide(i8x16.Splat))
      .typecase(21, byte.as[i8x16.ExtractLaneS])
      .typecase(22, byte.as[i8x16.ExtractLaneU])
      .typecase(23, byte.as[i8x16.ReplaceLane])
      .typecase(35, provide(i8x16.Eq))
      .typecase(36, provide(i8x16.Ne))
      .typecase(37, provide(i8x16.LtS))
      .typecase(38, provide(i8x16.LtU))
      .typecase(39, provide(i8x16.GtS))
      .typecase(40, provide(i8x16.GtU))
      .typecase(41, provide(i8x16.LeS))
      .typecase(42, provide(i8x16.LeU))
      .typecase(43, provide(i8x16.GeS))
      .typecase(44, provide(i8x16.GeU))
      .typecase(96, provide(i8x16.Abs))
      .typecase(97, provide(i8x16.Neg))
      .typecase(98, provide(i8x16.Popcnt))
      .typecase(99, provide(i8x16.AllTrue))
      .typecase(100, provide(i8x16.Bitmask))
      .typecase(101, provide(i8x16.NarrowI16x8S))
      .typecase(102, provide(i8x16.NarrowI16x8U))
      .typecase(107, provide(i8x16.Shl))
      .typecase(108, provide(i8x16.ShrS))
      .typecase(109, provide(i8x16.ShrU))
      .typecase(110, provide(i8x16.Add))
      .typecase(111, provide(i8x16.AddSatS))
      .typecase(112, provide(i8x16.AddSatU))
      .typecase(113, provide(i8x16.Sub))
      .typecase(114, provide(i8x16.SubSatS))
      .typecase(115, provide(i8x16.SubSatU))
      .typecase(118, provide(i8x16.MinS))
      .typecase(119, provide(i8x16.MinU))
      .typecase(120, provide(i8x16.MaxS))
      .typecase(121, provide(i8x16.MaxU))
      .typecase(123, provide(i8x16.AvgrU))
      // i16x8
      .typecase(24, byte.as[i16x8.ExtractLaneS])
      .typecase(25, byte.as[i16x8.ExtractLaneU])
      .typecase(26, byte.as[i16x8.ReplaceLane])
      .typecase(16, provide(i16x8.Splat))
      .typecase(45, provide(i16x8.Eq))
      .typecase(46, provide(i16x8.Ne))
      .typecase(47, provide(i16x8.LtS))
      .typecase(48, provide(i16x8.LtU))
      .typecase(49, provide(i16x8.GtS))
      .typecase(50, provide(i16x8.GtU))
      .typecase(51, provide(i16x8.LeS))
      .typecase(52, provide(i16x8.LeU))
      .typecase(53, provide(i16x8.GeS))
      .typecase(54, provide(i16x8.GeU))
      .typecase(124, provide(i16x8.ExtaddPairwiseI8x16S))
      .typecase(125, provide(i16x8.ExtaddPairwiseI8x16U))
      .typecase(128, provide(i16x8.Abs))
      .typecase(129, provide(i16x8.Neg))
      .typecase(130, provide(i16x8.Q15MulrSatS))
      .typecase(131, provide(i16x8.AllTrue))
      .typecase(132, provide(i16x8.Bitmask))
      .typecase(133, provide(i16x8.NarrowI32x4S))
      .typecase(134, provide(i16x8.NarrowI32x4U))
      .typecase(135, provide(i16x8.ExtendLowI8x16S))
      .typecase(136, provide(i16x8.ExtendHighI8x16S))
      .typecase(137, provide(i16x8.ExtendLowI8x16U))
      .typecase(138, provide(i16x8.ExtendHighI8x16U))
      .typecase(139, provide(i16x8.Shl))
      .typecase(140, provide(i16x8.ShrS))
      .typecase(141, provide(i16x8.ShrU))
      .typecase(142, provide(i16x8.Add))
      .typecase(143, provide(i16x8.AddSatS))
      .typecase(144, provide(i16x8.AddSatU))
      .typecase(145, provide(i16x8.Sub))
      .typecase(146, provide(i16x8.SubSatS))
      .typecase(147, provide(i16x8.SubSatU))
      .typecase(149, provide(i16x8.Mul))
      .typecase(150, provide(i16x8.MinS))
      .typecase(151, provide(i16x8.MinU))
      .typecase(152, provide(i16x8.MaxS))
      .typecase(153, provide(i16x8.MaxU))
      .typecase(155, provide(i16x8.AvgrU))
      .typecase(156, provide(i16x8.ExtmulLowI8x16S))
      .typecase(157, provide(i16x8.ExtmulHighI8x16S))
      .typecase(158, provide(i16x8.ExtmulLowI8x16U))
      .typecase(159, provide(i16x8.ExtmulHighI8x16U))
      // i32x4
      .typecase(27, byte.as[i32x4.ExtractLane])
      .typecase(28, byte.as[i32x4.ReplaceLane])
      .typecase(17, provide(i32x4.Splat))
      .typecase(55, provide(i32x4.Eq))
      .typecase(56, provide(i32x4.Ne))
      .typecase(57, provide(i32x4.LtS))
      .typecase(58, provide(i32x4.LtU))
      .typecase(59, provide(i32x4.GtS))
      .typecase(60, provide(i32x4.GtU))
      .typecase(61, provide(i32x4.LeS))
      .typecase(62, provide(i32x4.LeU))
      .typecase(63, provide(i32x4.GeS))
      .typecase(64, provide(i32x4.GeU))
      .typecase(126, provide(i32x4.ExtaddPairwiseI16x8S))
      .typecase(127, provide(i32x4.ExtaddPairwiseI16x8U))
      .typecase(160, provide(i32x4.Abs))
      .typecase(161, provide(i32x4.Neg))
      .typecase(163, provide(i32x4.AllTrue))
      .typecase(164, provide(i32x4.Bitmask))
      .typecase(167, provide(i32x4.ExtendLowI16x8S))
      .typecase(168, provide(i32x4.ExtendHighI16x8S))
      .typecase(169, provide(i32x4.ExtendLowI16x8U))
      .typecase(170, provide(i32x4.ExtendHighI16x8U))
      .typecase(171, provide(i32x4.Shl))
      .typecase(172, provide(i32x4.ShrS))
      .typecase(173, provide(i32x4.ShrU))
      .typecase(174, provide(i32x4.Add))
      .typecase(177, provide(i32x4.Sub))
      .typecase(181, provide(i32x4.Mul))
      .typecase(182, provide(i32x4.MinS))
      .typecase(183, provide(i32x4.MinU))
      .typecase(184, provide(i32x4.MaxS))
      .typecase(185, provide(i32x4.MaxU))
      .typecase(186, provide(i32x4.DotI16x8S))
      .typecase(188, provide(i32x4.ExtmulLowI16x8S))
      .typecase(189, provide(i32x4.ExtmulHighI16x8S))
      .typecase(190, provide(i32x4.ExtmulLowI16x8U))
      .typecase(191, provide(i32x4.ExtmulHighI16x8U))
      .typecase(248, provide(i32x4.TruncSatF32x4S))
      .typecase(249, provide(i32x4.TruncSatF32x4U))
      .typecase(252, provide(i32x4.TruncSatF64x2SZero))
      .typecase(253, provide(i32x4.TruncSatF64x2UZero))
      // i64x2
      .typecase(29, byte.as[i64x2.ExtractLane])
      .typecase(30, byte.as[i64x2.ReplaceLane])
      .typecase(18, provide(i64x2.Splat))
      .typecase(65, provide(i64x2.Eq))
      .typecase(66, provide(i64x2.Ne))
      .typecase(67, provide(i64x2.LtS))
      .typecase(69, provide(i64x2.GtS))
      .typecase(71, provide(i64x2.LeS))
      .typecase(73, provide(i64x2.GeS))
      .typecase(192, provide(i64x2.Abs))
      .typecase(193, provide(i64x2.Neg))
      .typecase(195, provide(i64x2.AllTrue))
      .typecase(196, provide(i64x2.Bitmask))
      .typecase(199, provide(i64x2.ExtendLowI32x4S))
      .typecase(200, provide(i64x2.ExtendHighI32x4S))
      .typecase(201, provide(i64x2.ExtendLowI32x4U))
      .typecase(202, provide(i64x2.ExtendHighI32x4U))
      .typecase(203, provide(i64x2.Shl))
      .typecase(204, provide(i64x2.ShrS))
      .typecase(205, provide(i64x2.ShrU))
      .typecase(206, provide(i64x2.Add))
      .typecase(209, provide(i64x2.Sub))
      .typecase(213, provide(i64x2.Mul))
      .typecase(218, provide(i64x2.ExtmulLowI32x4S))
      .typecase(219, provide(i64x2.ExtmulHighI32x4S))
      .typecase(220, provide(i64x2.ExtmulLowI32x4U))
      .typecase(221, provide(i64x2.ExtmulHighI32x4U))
      // f32x4
      .typecase(31, byte.as[f32x4.ExtractLane])
      .typecase(32, byte.as[f32x4.ReplaceLane])
      .typecase(19, provide(f32x4.Splat))
      .typecase(70, provide(f32x4.Lt))
      .typecase(68, provide(f32x4.Gt))
      .typecase(72, provide(f32x4.Le))
      .typecase(74, provide(f32x4.Ge))
      .typecase(94, provide(f32x4.DemoteF64x2Zero))
      .typecase(97, provide(f32x4.Eq))
      .typecase(98, provide(f32x4.Ne))
      .typecase(222, provide(f32x4.Abs))
      .typecase(223, provide(f32x4.Neg))
      .typecase(224, provide(f32x4.Sqrt))
      .typecase(225, provide(f32x4.Add))
      .typecase(226, provide(f32x4.Sub))
      .typecase(227, provide(f32x4.Mul))
      .typecase(228, provide(f32x4.Div))
      .typecase(229, provide(f32x4.Min))
      .typecase(230, provide(f32x4.Max))
      .typecase(231, provide(f32x4.PMin))
      .typecase(232, provide(f32x4.PMax))
      .typecase(250, provide(f32x4.ConvertI32x4S))
      .typecase(251, provide(f32x4.ConvertI32x4U))
      // f64x2
      .typecase(33, byte.as[f64x2.ExtractLane])
      .typecase(34, byte.as[f64x2.ReplaceLane])
      .typecase(20, provide(f64x2.Splat))
      .typecase(75, provide(f64x2.Lt))
      .typecase(76, provide(f64x2.Gt))
      .typecase(79, provide(f64x2.Le))
      .typecase(81, provide(f64x2.Ge))
      .typecase(95, provide(f64x2.PromoteLowF32x4))
      .typecase(99, provide(f64x2.Eq))
      .typecase(100, provide(f64x2.Ne))
      .typecase(233, provide(f64x2.Abs))
      .typecase(234, provide(f64x2.Neg))
      .typecase(235, provide(f64x2.Sqrt))
      .typecase(236, provide(f64x2.Add))
      .typecase(237, provide(f64x2.Sub))
      .typecase(238, provide(f64x2.Mul))
      .typecase(239, provide(f64x2.Div))
      .typecase(240, provide(f64x2.Min))
      .typecase(241, provide(f64x2.Max))
      .typecase(242, provide(f64x2.PMin))
      .typecase(243, provide(f64x2.PMax))
      .typecase(254, provide(f64x2.ConvertLowI32x4S))
      .typecase(255, provide(f64x2.ConvertLowI32x4U))
  

  private val misc: Codec[Miscop] = {
    discriminated[Miscop]
      .by(varuint32)
      .typecase(0x00, provide(i32.TruncSatSF32))
      .typecase(0x01, provide(i32.TruncSatUF32))
      .typecase(0x02, provide(i32.TruncSatSF64))
      .typecase(0x03, provide(i32.TruncSatUF64))
      .typecase(0x04, provide(i64.TruncSatSF32))
      .typecase(0x05, provide(i64.TruncSatUF32))
      .typecase(0x06, provide(i64.TruncSatSF64))
      .typecase(0x07, provide(i64.TruncSatUF64))
      .typecase(0x08, (varuint32 <~ constant(0x0)).as[MemoryInit])
      .typecase(0x09, (varuint32).as[DataDrop])
      .typecase(0x0a, (constant(0x00) ~> constant (0x00) ~> provide(MemoryCopy)))
      .typecase(0x0b, (constant(0x00) ~> provide(MemoryFill)))
      .typecase(0x0c, (varuint32 :: varuint32).as[TableInit])
      .typecase(0x0d, (varuint32).as[ElemDrop])
      .typecase(0x0e, (varuint32 :: varuint32).as[TableCopy])
      .typecase(0x0f, (varuint32).as[TableGrow])
      .typecase(0x10, (varuint32).as[TableSize])
      .typecase(0x11, (varuint32).as[TableFill])
  }

  val opcode: Codec[OpCode] = new Codec[OpCode] {
    def decode(bits: BitVector): Attempt[DecodeResult[OpCode]] =
      if (bits.size < 8) {
        Attempt.failure(Err("at least 8 bits are expected"))
      } else {
        val (head, tail) = bits.splitAt(8)
        val byte = head.toByte()
        OpCode.withValueOpt(byte & 0xff) match {
          case Some(opcode) => Attempt.successful(DecodeResult(opcode, tail))
          case None         => Attempt.failure(Err(f"Unknown opcode 0x$byte%02x"))
        }
      }
    def encode(opcode: OpCode): Attempt[BitVector] =
      Attempt.successful(BitVector.fromByte(opcode.toByte))
    def sizeBound: SizeBound = SizeBound.exact(8L)

  }

  val instruction: Codec[Inst] = new Codec[Inst] {

    def decode(bits: BitVector): Attempt[DecodeResult[Inst]] =
      opcode.decode(bits).flatMap {
        case DecodeResult(opcode, remainder) =>
          (opcode: @switch) match {
            case OpCode.Unreachable =>
              Attempt.successful(DecodeResult(Unreachable, remainder))
            case OpCode.Nop     => Attempt.successful(DecodeResult(Nop, remainder))
            case OpCode.Block   => block.decode(remainder).map(_.map(Block))
            case OpCode.Loop    => block.decode(remainder).map(_.map(Loop))
            case OpCode.If      => ifThenElse.decode(remainder).map(_.map(If))
            case OpCode.Br      => varuint32.decode(remainder).map(_.map(Br))
            case OpCode.BrIf    => varuint32.decode(remainder).map(_.map(BrIf))
            case OpCode.BrTable => brtable.decode(remainder).map(_.map(BrTable))
            case OpCode.Throw   => varuint32.decode(remainder).map(_.map(Throw))
            case OpCode.ThrowRef => Attempt.successful(DecodeResult(ThrowRef, remainder))
            case OpCode.TryTable => tryTable.decode(remainder).map(_.map(TryTable))
            case OpCode.RefNull => referenceType.decode(remainder).map(_.map(RefNull))
            case OpCode.RefIsNull =>
              Attempt.successful(DecodeResult(RefIsNull, remainder))
            case OpCode.RefFunc =>
              varuint32.decode(remainder).map(_.map(RefFunc))
            case OpCode.Return =>
              Attempt.successful(DecodeResult(Return, remainder))
            case OpCode.Call => varuint32.decode(remainder).map(_.map(Call))
            case OpCode.CallIndirect =>
              callindirect.decode(remainder).map(_.map { case (typeIdx, tableIdx) => CallIndirect(tableIdx, typeIdx) })
            case OpCode.Drop =>
              Attempt.successful(DecodeResult(Drop, remainder))
            case OpCode.Select =>
              Attempt.successful(DecodeResult(Select, remainder))
            case OpCode.SelectReturns =>
              vectorOfN(varuint32, valType).decode(remainder).map(_.map(SelectReturns))
            case OpCode.LocalGet =>
              varuint32.decode(remainder).map(_.map(LocalGet))
            case OpCode.LocalSet =>
              varuint32.decode(remainder).map(_.map(LocalSet))
            case OpCode.LocalTee =>
              varuint32.decode(remainder).map(_.map(LocalTee))
            case OpCode.GlobalGet =>
              varuint32.decode(remainder).map(_.map(GlobalGet))
            case OpCode.GlobalSet =>
              varuint32.decode(remainder).map(_.map(GlobalSet))
            case OpCode.TableGet =>
              varuint32.decode(remainder).map(_.map(TableGet))
            case OpCode.TableSet =>
              varuint32.decode(remainder).map(_.map(TableSet))
            case OpCode.I32Load => memarg.decode(remainder).map(_.map(i32.Load))
            case OpCode.I64Load => memarg.decode(remainder).map(_.map(i64.Load))
            case OpCode.F32Load => memarg.decode(remainder).map(_.map(f32.Load))
            case OpCode.F64Load => memarg.decode(remainder).map(_.map(f64.Load))
            case OpCode.I32Load8S =>
              memarg.decode(remainder).map(_.map(i32.Load8S))
            case OpCode.I32Load8U =>
              memarg.decode(remainder).map(_.map(i32.Load8U))
            case OpCode.I32Load16S =>
              memarg.decode(remainder).map(_.map(i32.Load16S))
            case OpCode.I32Load16U =>
              memarg.decode(remainder).map(_.map(i32.Load16U))
            case OpCode.I64Load8S =>
              memarg.decode(remainder).map(_.map(i64.Load8S))
            case OpCode.I64Load8U =>
              memarg.decode(remainder).map(_.map(i64.Load8U))
            case OpCode.I64Load16S =>
              memarg.decode(remainder).map(_.map(i64.Load16S))
            case OpCode.I64Load16U =>
              memarg.decode(remainder).map(_.map(i64.Load16U))
            case OpCode.I64Load32S =>
              memarg.decode(remainder).map(_.map(i64.Load32S))
            case OpCode.I64Load32U =>
              memarg.decode(remainder).map(_.map(i64.Load32U))
            case OpCode.I32Store =>
              memarg.decode(remainder).map(_.map(i32.Store))
            case OpCode.I64Store =>
              memarg.decode(remainder).map(_.map(i64.Store))
            case OpCode.F32Store =>
              memarg.decode(remainder).map(_.map(f32.Store))
            case OpCode.F64Store =>
              memarg.decode(remainder).map(_.map(f64.Store))
            case OpCode.I32Store8 =>
              memarg.decode(remainder).map(_.map(i32.Store8))
            case OpCode.I32Store16 =>
              memarg.decode(remainder).map(_.map(i32.Store16))
            case OpCode.I64Store8 =>
              memarg.decode(remainder).map(_.map(i64.Store8))
            case OpCode.I64Store16 =>
              memarg.decode(remainder).map(_.map(i64.Store16))
            case OpCode.I64Store32 =>
              memarg.decode(remainder).map(_.map(i64.Store32))
            case OpCode.MemorySize =>
              constant(hex"00").decode(remainder).map(_.map(_ => MemorySize))
            case OpCode.MemoryGrow =>
              constant(hex"00").decode(remainder).map(_.map(_ => MemoryGrow))
            case OpCode.I32Const =>
              varint32.decode(remainder).map(_.map(i32.Const))
            case OpCode.I64Const =>
              varint64.decode(remainder).map(_.map(i64.Const))
            case OpCode.F32Const =>
              floatL.decode(remainder).map(_.map(f32.Const))
            case OpCode.F64Const =>
              doubleL.decode(remainder).map(_.map(f64.Const))
            case OpCode.I32Eqz =>
              Attempt.successful(DecodeResult(i32.Eqz, remainder))
            case OpCode.I32Eq =>
              Attempt.successful(DecodeResult(i32.Eq, remainder))
            case OpCode.I32Ne =>
              Attempt.successful(DecodeResult(i32.Ne, remainder))
            case OpCode.I32LtS =>
              Attempt.successful(DecodeResult(i32.LtS, remainder))
            case OpCode.I32LtU =>
              Attempt.successful(DecodeResult(i32.LtU, remainder))
            case OpCode.I32GtS =>
              Attempt.successful(DecodeResult(i32.GtS, remainder))
            case OpCode.I32GtU =>
              Attempt.successful(DecodeResult(i32.GtU, remainder))
            case OpCode.I32LeS =>
              Attempt.successful(DecodeResult(i32.LeS, remainder))
            case OpCode.I32LeU =>
              Attempt.successful(DecodeResult(i32.LeU, remainder))
            case OpCode.I32GeS =>
              Attempt.successful(DecodeResult(i32.GeS, remainder))
            case OpCode.I32GeU =>
              Attempt.successful(DecodeResult(i32.GeU, remainder))
            case OpCode.I64Eqz =>
              Attempt.successful(DecodeResult(i64.Eqz, remainder))
            case OpCode.I64Eq =>
              Attempt.successful(DecodeResult(i64.Eq, remainder))
            case OpCode.I64Ne =>
              Attempt.successful(DecodeResult(i64.Ne, remainder))
            case OpCode.I64LtS =>
              Attempt.successful(DecodeResult(i64.LtS, remainder))
            case OpCode.I64LtU =>
              Attempt.successful(DecodeResult(i64.LtU, remainder))
            case OpCode.I64GtS =>
              Attempt.successful(DecodeResult(i64.GtS, remainder))
            case OpCode.I64GtU =>
              Attempt.successful(DecodeResult(i64.GtU, remainder))
            case OpCode.I64LeS =>
              Attempt.successful(DecodeResult(i64.LeS, remainder))
            case OpCode.I64LeU =>
              Attempt.successful(DecodeResult(i64.LeU, remainder))
            case OpCode.I64GeS =>
              Attempt.successful(DecodeResult(i64.GeS, remainder))
            case OpCode.I64GeU =>
              Attempt.successful(DecodeResult(i64.GeU, remainder))
            case OpCode.F32Eq =>
              Attempt.successful(DecodeResult(f32.Eq, remainder))
            case OpCode.F32Ne =>
              Attempt.successful(DecodeResult(f32.Ne, remainder))
            case OpCode.F32Lt =>
              Attempt.successful(DecodeResult(f32.Lt, remainder))
            case OpCode.F32Gt =>
              Attempt.successful(DecodeResult(f32.Gt, remainder))
            case OpCode.F32Le =>
              Attempt.successful(DecodeResult(f32.Le, remainder))
            case OpCode.F32Ge =>
              Attempt.successful(DecodeResult(f32.Ge, remainder))
            case OpCode.F64Eq =>
              Attempt.successful(DecodeResult(f64.Eq, remainder))
            case OpCode.F64Ne =>
              Attempt.successful(DecodeResult(f64.Ne, remainder))
            case OpCode.F64Lt =>
              Attempt.successful(DecodeResult(f64.Lt, remainder))
            case OpCode.F64Gt =>
              Attempt.successful(DecodeResult(f64.Gt, remainder))
            case OpCode.F64Le =>
              Attempt.successful(DecodeResult(f64.Le, remainder))
            case OpCode.F64Ge =>
              Attempt.successful(DecodeResult(f64.Ge, remainder))
            case OpCode.I32Clz =>
              Attempt.successful(DecodeResult(i32.Clz, remainder))
            case OpCode.I32Ctz =>
              Attempt.successful(DecodeResult(i32.Ctz, remainder))
            case OpCode.I32Popcnt =>
              Attempt.successful(DecodeResult(i32.Popcnt, remainder))
            case OpCode.I32Add =>
              Attempt.successful(DecodeResult(i32.Add, remainder))
            case OpCode.I32Sub =>
              Attempt.successful(DecodeResult(i32.Sub, remainder))
            case OpCode.I32Mul =>
              Attempt.successful(DecodeResult(i32.Mul, remainder))
            case OpCode.I32DivS =>
              Attempt.successful(DecodeResult(i32.DivS, remainder))
            case OpCode.I32DivU =>
              Attempt.successful(DecodeResult(i32.DivU, remainder))
            case OpCode.I32RemS =>
              Attempt.successful(DecodeResult(i32.RemS, remainder))
            case OpCode.I32RemU =>
              Attempt.successful(DecodeResult(i32.RemU, remainder))
            case OpCode.I32And =>
              Attempt.successful(DecodeResult(i32.And, remainder))
            case OpCode.I32Or =>
              Attempt.successful(DecodeResult(i32.Or, remainder))
            case OpCode.I32Xor =>
              Attempt.successful(DecodeResult(i32.Xor, remainder))
            case OpCode.I32Shl =>
              Attempt.successful(DecodeResult(i32.Shl, remainder))
            case OpCode.I32ShrS =>
              Attempt.successful(DecodeResult(i32.ShrS, remainder))
            case OpCode.I32ShrU =>
              Attempt.successful(DecodeResult(i32.ShrU, remainder))
            case OpCode.I32Rotl =>
              Attempt.successful(DecodeResult(i32.Rotl, remainder))
            case OpCode.I32Rotr =>
              Attempt.successful(DecodeResult(i32.Rotr, remainder))
            case OpCode.I64Clz =>
              Attempt.successful(DecodeResult(i64.Clz, remainder))
            case OpCode.I64Ctz =>
              Attempt.successful(DecodeResult(i64.Ctz, remainder))
            case OpCode.I64Popcnt =>
              Attempt.successful(DecodeResult(i64.Popcnt, remainder))
            case OpCode.I64Add =>
              Attempt.successful(DecodeResult(i64.Add, remainder))
            case OpCode.I64Sub =>
              Attempt.successful(DecodeResult(i64.Sub, remainder))
            case OpCode.I64Mul =>
              Attempt.successful(DecodeResult(i64.Mul, remainder))
            case OpCode.I64DivS =>
              Attempt.successful(DecodeResult(i64.DivS, remainder))
            case OpCode.I64DivU =>
              Attempt.successful(DecodeResult(i64.DivU, remainder))
            case OpCode.I64RemS =>
              Attempt.successful(DecodeResult(i64.RemS, remainder))
            case OpCode.I64RemU =>
              Attempt.successful(DecodeResult(i64.RemU, remainder))
            case OpCode.I64And =>
              Attempt.successful(DecodeResult(i64.And, remainder))
            case OpCode.I64Or =>
              Attempt.successful(DecodeResult(i64.Or, remainder))
            case OpCode.I64Xor =>
              Attempt.successful(DecodeResult(i64.Xor, remainder))
            case OpCode.I64Shl =>
              Attempt.successful(DecodeResult(i64.Shl, remainder))
            case OpCode.I64ShrS =>
              Attempt.successful(DecodeResult(i64.ShrS, remainder))
            case OpCode.I64ShrU =>
              Attempt.successful(DecodeResult(i64.ShrU, remainder))
            case OpCode.I64Rotl =>
              Attempt.successful(DecodeResult(i64.Rotl, remainder))
            case OpCode.I64Rotr =>
              Attempt.successful(DecodeResult(i64.Rotr, remainder))
            case OpCode.F32Abs =>
              Attempt.successful(DecodeResult(f32.Abs, remainder))
            case OpCode.F32Neg =>
              Attempt.successful(DecodeResult(f32.Neg, remainder))
            case OpCode.F32Ceil =>
              Attempt.successful(DecodeResult(f32.Ceil, remainder))
            case OpCode.F32Floor =>
              Attempt.successful(DecodeResult(f32.Floor, remainder))
            case OpCode.F32Trunc =>
              Attempt.successful(DecodeResult(f32.Trunc, remainder))
            case OpCode.F32Nearest =>
              Attempt.successful(DecodeResult(f32.Nearest, remainder))
            case OpCode.F32Sqrt =>
              Attempt.successful(DecodeResult(f32.Sqrt, remainder))
            case OpCode.F32Add =>
              Attempt.successful(DecodeResult(f32.Add, remainder))
            case OpCode.F32Sub =>
              Attempt.successful(DecodeResult(f32.Sub, remainder))
            case OpCode.F32Mul =>
              Attempt.successful(DecodeResult(f32.Mul, remainder))
            case OpCode.F32Div =>
              Attempt.successful(DecodeResult(f32.Div, remainder))
            case OpCode.F32Min =>
              Attempt.successful(DecodeResult(f32.Min, remainder))
            case OpCode.F32Max =>
              Attempt.successful(DecodeResult(f32.Max, remainder))
            case OpCode.F32Copysign =>
              Attempt.successful(DecodeResult(f32.Copysign, remainder))
            case OpCode.F64Abs =>
              Attempt.successful(DecodeResult(f64.Abs, remainder))
            case OpCode.F64Neg =>
              Attempt.successful(DecodeResult(f64.Neg, remainder))
            case OpCode.F64Ceil =>
              Attempt.successful(DecodeResult(f64.Ceil, remainder))
            case OpCode.F64Floor =>
              Attempt.successful(DecodeResult(f64.Floor, remainder))
            case OpCode.F64Trunc =>
              Attempt.successful(DecodeResult(f64.Trunc, remainder))
            case OpCode.F64Nearest =>
              Attempt.successful(DecodeResult(f64.Nearest, remainder))
            case OpCode.F64Sqrt =>
              Attempt.successful(DecodeResult(f64.Sqrt, remainder))
            case OpCode.F64Add =>
              Attempt.successful(DecodeResult(f64.Add, remainder))
            case OpCode.F64Sub =>
              Attempt.successful(DecodeResult(f64.Sub, remainder))
            case OpCode.F64Mul =>
              Attempt.successful(DecodeResult(f64.Mul, remainder))
            case OpCode.F64Div =>
              Attempt.successful(DecodeResult(f64.Div, remainder))
            case OpCode.F64Min =>
              Attempt.successful(DecodeResult(f64.Min, remainder))
            case OpCode.F64Max =>
              Attempt.successful(DecodeResult(f64.Max, remainder))
            case OpCode.F64Copysign =>
              Attempt.successful(DecodeResult(f64.Copysign, remainder))
            case OpCode.I32WrapI64 =>
              Attempt.successful(DecodeResult(i32.WrapI64, remainder))
            case OpCode.I32TruncSF32 =>
              Attempt.successful(DecodeResult(i32.TruncSF32, remainder))
            case OpCode.I32TruncUF32 =>
              Attempt.successful(DecodeResult(i32.TruncUF32, remainder))
            case OpCode.I32TruncSF64 =>
              Attempt.successful(DecodeResult(i32.TruncSF64, remainder))
            case OpCode.I32TruncUF64 =>
              Attempt.successful(DecodeResult(i32.TruncUF64, remainder))
            case OpCode.I64ExtendSI32 =>
              Attempt.successful(DecodeResult(i64.ExtendSI32, remainder))
            case OpCode.I64ExtendUI32 =>
              Attempt.successful(DecodeResult(i64.ExtendUI32, remainder))
            case OpCode.I64TruncSF32 =>
              Attempt.successful(DecodeResult(i64.TruncSF32, remainder))
            case OpCode.I64TruncUF32 =>
              Attempt.successful(DecodeResult(i64.TruncUF32, remainder))
            case OpCode.I64TruncSF64 =>
              Attempt.successful(DecodeResult(i64.TruncSF64, remainder))
            case OpCode.I64TruncUF64 =>
              Attempt.successful(DecodeResult(i64.TruncUF64, remainder))
            case OpCode.F32ConvertSI32 =>
              Attempt.successful(DecodeResult(f32.ConvertSI32, remainder))
            case OpCode.F32ConvertUI32 =>
              Attempt.successful(DecodeResult(f32.ConvertUI32, remainder))
            case OpCode.F32ConvertSI64 =>
              Attempt.successful(DecodeResult(f32.ConvertSI64, remainder))
            case OpCode.F32ConvertUI64 =>
              Attempt.successful(DecodeResult(f32.ConvertUI64, remainder))
            case OpCode.F32DemoteF64 =>
              Attempt.successful(DecodeResult(f32.DemoteF64, remainder))
            case OpCode.F64ConvertSI32 =>
              Attempt.successful(DecodeResult(f64.ConvertSI32, remainder))
            case OpCode.F64ConvertUI32 =>
              Attempt.successful(DecodeResult(f64.ConvertUI32, remainder))
            case OpCode.F64ConvertSI64 =>
              Attempt.successful(DecodeResult(f64.ConvertSI64, remainder))
            case OpCode.F64ConvertUI64 =>
              Attempt.successful(DecodeResult(f64.ConvertUI64, remainder))
            case OpCode.F64PromoteF32 =>
              Attempt.successful(DecodeResult(f64.PromoteF32, remainder))
            case OpCode.I32ReinterpretF32 =>
              Attempt.successful(DecodeResult(i32.ReinterpretF32, remainder))
            case OpCode.I64ReinterpretF64 =>
              Attempt.successful(DecodeResult(i64.ReinterpretF64, remainder))
            case OpCode.F32ReinterpretI32 =>
              Attempt.successful(DecodeResult(f32.ReinterpretI32, remainder))
            case OpCode.F64ReinterpretI64 =>
              Attempt.successful(DecodeResult(f64.ReinterpretI64, remainder))
            case OpCode.I32Extend8S =>
              Attempt.successful(DecodeResult(i32.Extend8S, remainder))
            case OpCode.I32Extend16S =>
              Attempt.successful(DecodeResult(i32.Extend16S, remainder))
            case OpCode.I64Extend8S =>
              Attempt.successful(DecodeResult(i64.Extend8S, remainder))
            case OpCode.I64Extend16S =>
              Attempt.successful(DecodeResult(i64.Extend16S, remainder))
            case OpCode.I64Extend32S =>
              Attempt.successful(DecodeResult(i64.Extend32S, remainder))
            case OpCode.VectorOp => vectorInst.decode(remainder)
            case OpCode.MiscOp => misc.decode(remainder)
            case _ =>
              Attempt.Failure(Err(f"Unknown opcode 0x$opcode%02x"))
          }
      }

    def encode(inst: Inst): Attempt[BitVector] = {
      inst match {
        case Unreachable =>
          Attempt.successful(BitVector.fromByte(OpCode.Unreachable.toByte))
        case Nop => Attempt.successful(BitVector.fromByte(OpCode.Nop.toByte))
        case Block(tpe, insts) =>
          block
            .encode(tpe ~ insts)
            .map(BitVector.fromByte(OpCode.Block.toByte) ++ _)
        case Loop(tpe, insts) =>
          block
            .encode(tpe ~ insts)
            .map(BitVector.fromByte(OpCode.Loop.toByte) ++ _)
        case If(tpe, thenInst, elseInst) =>
          ifThenElse
            .encode(tpe ~ thenInst ~ elseInst)
            .map(BitVector.fromByte(OpCode.If.toByte) ++ _)
        case Br(lbl) =>
          varuint32.encode(lbl).map(BitVector.fromByte(OpCode.Br.toByte) ++ _)
        case BrIf(lbl) =>
          varuint32.encode(lbl).map(BitVector.fromByte(OpCode.BrIf.toByte) ++ _)
        case BrTable(lbls, lbl) =>
          brtable
            .encode(lbls ~ lbl)
            .map(BitVector.fromByte(OpCode.BrTable.toByte) ++ _)
        case RefNull(tpe) =>
          referenceType
            .encode(tpe)
            .map(BitVector.fromByte(OpCode.RefNull.toByte) ++ _)
        case RefIsNull =>
          Attempt.successful(BitVector.fromByte(OpCode.RefIsNull.toByte))
        case RefFunc(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(OpCode.RefFunc.toByte) ++ _)
        case Return =>
          Attempt.successful(BitVector.fromByte(OpCode.Return.toByte))
        case Call(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(OpCode.Call.toByte) ++ _)
        case CallIndirect(tableIdx, typeIdx) =>
          callindirect
            .encode((tableIdx, typeIdx))
            .map(BitVector.fromByte(OpCode.CallIndirect.toByte) ++ _)
        case Drop => Attempt.successful(BitVector.fromByte(OpCode.Drop.toByte))
        case Select =>
          Attempt.successful(BitVector.fromByte(OpCode.Select.toByte))
        case SelectReturns(tpes) =>
          vectorOfN(varuint32, valType)
            .encode(tpes)
            .map(BitVector.fromByte(OpCode.SelectReturns.toByte) ++ _)
        case LocalGet(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case LocalSet(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case LocalTee(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case GlobalGet(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case GlobalSet(idx) =>
          varuint32.encode(idx).map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case MemoryInst(align, offset) =>
          memarg
            .encode(align -> offset)
            .map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case MemorySize =>
          constant(hex"00")
            .encode(())
            .map(BitVector.fromByte(OpCode.MemorySize.toByte) ++ _)
        case MemoryGrow =>
          constant(hex"00")
            .encode(())
            .map(BitVector.fromByte(OpCode.MemoryGrow.toByte) ++ _)
        case MemoryFill =>
          constant(hex"00")
            .encode(())
            .map(BitVector.fromByte(inst.opcode.toByte) ++ _) // handling the opcode like this is probably wrong here!
        case MemoryCopy =>
          (constant(hex"00") ~ constant(hex"00"))
            .encode((), ())
            .map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case MemoryInit(idx) =>
          varuint32
            .encode(idx)
            .map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case DataDrop(idx) =>
          varuint32
            .encode(idx)
            .map(BitVector.fromByte(inst.opcode.toByte) ++ _)
        case i32.Const(v) =>
          varint32
            .encode(v)
            .map(BitVector.fromByte(OpCode.I32Const.toByte) ++ _)
        case i64.Const(v) =>
          varint64
            .encode(v)
            .map(BitVector.fromByte(OpCode.I64Const.toByte) ++ _)
        case f32.Const(v) =>
          floatL.encode(v).map(BitVector.fromByte(OpCode.F32Const.toByte) ++ _)
        case f64.Const(v) =>
          doubleL.encode(v).map(BitVector.fromByte(OpCode.F64Const.toByte) ++ _)
        case i32.Eqz =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Eqz.toByte))
        case i32.Eq =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Eq.toByte))
        case i32.Ne =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Ne.toByte))
        case i32.LtS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32LtS.toByte))
        case i32.LtU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32LtU.toByte))
        case i32.GtS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32GtS.toByte))
        case i32.GtU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32GtU.toByte))
        case i32.LeS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32LeS.toByte))
        case i32.LeU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32LeU.toByte))
        case i32.GeS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32GeS.toByte))
        case i32.GeU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32GeU.toByte))
        case i64.Eqz =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Eqz.toByte))
        case i64.Eq =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Eq.toByte))
        case i64.Ne =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Ne.toByte))
        case i64.LtS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64LtS.toByte))
        case i64.LtU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64LtU.toByte))
        case i64.GtS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64GtS.toByte))
        case i64.GtU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64GtU.toByte))
        case i64.LeS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64LeS.toByte))
        case i64.LeU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64LeU.toByte))
        case i64.GeS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64GeS.toByte))
        case i64.GeU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64GeU.toByte))
        case f32.Eq =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Eq.toByte))
        case f32.Ne =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Ne.toByte))
        case f32.Lt =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Lt.toByte))
        case f32.Gt =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Gt.toByte))
        case f32.Le =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Le.toByte))
        case f32.Ge =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Ge.toByte))
        case f64.Eq =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Eq.toByte))
        case f64.Ne =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Ne.toByte))
        case f64.Lt =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Lt.toByte))
        case f64.Gt =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Gt.toByte))
        case f64.Le =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Le.toByte))
        case f64.Ge =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Ge.toByte))
        case i32.Clz =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Clz.toByte))
        case i32.Ctz =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Ctz.toByte))
        case i32.Popcnt =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Popcnt.toByte))
        case i32.Add =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Add.toByte))
        case i32.Sub =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Sub.toByte))
        case i32.Mul =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Mul.toByte))
        case i32.DivS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32DivS.toByte))
        case i32.DivU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32DivU.toByte))
        case i32.RemS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32RemS.toByte))
        case i32.RemU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32RemU.toByte))
        case i32.And =>
          Attempt.successful(BitVector.fromByte(OpCode.I32And.toByte))
        case i32.Or =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Or.toByte))
        case i32.Xor =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Xor.toByte))
        case i32.Shl =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Shl.toByte))
        case i32.ShrS =>
          Attempt.successful(BitVector.fromByte(OpCode.I32ShrS.toByte))
        case i32.ShrU =>
          Attempt.successful(BitVector.fromByte(OpCode.I32ShrU.toByte))
        case i32.Rotl =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Rotl.toByte))
        case i32.Rotr =>
          Attempt.successful(BitVector.fromByte(OpCode.I32Rotr.toByte))
        case i64.Clz =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Clz.toByte))
        case i64.Ctz =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Ctz.toByte))
        case i64.Popcnt =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Popcnt.toByte))
        case i64.Add =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Add.toByte))
        case i64.Sub =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Sub.toByte))
        case i64.Mul =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Mul.toByte))
        case i64.DivS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64DivS.toByte))
        case i64.DivU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64DivU.toByte))
        case i64.RemS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64RemS.toByte))
        case i64.RemU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64RemU.toByte))
        case i64.And =>
          Attempt.successful(BitVector.fromByte(OpCode.I64And.toByte))
        case i64.Or =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Or.toByte))
        case i64.Xor =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Xor.toByte))
        case i64.Shl =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Shl.toByte))
        case i64.ShrS =>
          Attempt.successful(BitVector.fromByte(OpCode.I64ShrS.toByte))
        case i64.ShrU =>
          Attempt.successful(BitVector.fromByte(OpCode.I64ShrU.toByte))
        case i64.Rotl =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Rotl.toByte))
        case i64.Rotr =>
          Attempt.successful(BitVector.fromByte(OpCode.I64Rotr.toByte))
        case f32.Abs =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Abs.toByte))
        case f32.Neg =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Neg.toByte))
        case f32.Ceil =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Ceil.toByte))
        case f32.Floor =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Floor.toByte))
        case f32.Trunc =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Trunc.toByte))
        case f32.Nearest =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Nearest.toByte))
        case f32.Sqrt =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Sqrt.toByte))
        case f32.Add =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Add.toByte))
        case f32.Sub =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Sub.toByte))
        case f32.Mul =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Mul.toByte))
        case f32.Div =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Div.toByte))
        case f32.Min =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Min.toByte))
        case f32.Max =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Max.toByte))
        case f32.Copysign =>
          Attempt.successful(BitVector.fromByte(OpCode.F32Copysign.toByte))
        case f64.Abs =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Abs.toByte))
        case f64.Neg =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Neg.toByte))
        case f64.Ceil =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Ceil.toByte))
        case f64.Floor =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Floor.toByte))
        case f64.Trunc =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Trunc.toByte))
        case f64.Nearest =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Nearest.toByte))
        case f64.Sqrt =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Sqrt.toByte))
        case f64.Add =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Add.toByte))
        case f64.Sub =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Sub.toByte))
        case f64.Mul =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Mul.toByte))
        case f64.Div =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Div.toByte))
        case f64.Min =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Min.toByte))
        case f64.Max =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Max.toByte))
        case f64.Copysign =>
          Attempt.successful(BitVector.fromByte(OpCode.F64Copysign.toByte))
        case i32.WrapI64 =>
          Attempt.successful(BitVector.fromByte(OpCode.I32WrapI64.toByte))
        case i32.TruncSF32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I32TruncSF32.toByte))
        case i32.TruncUF32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I32TruncUF32.toByte))
        case i32.TruncSF64 =>
          Attempt.successful(BitVector.fromByte(OpCode.I32TruncSF64.toByte))
        case i32.TruncUF64 =>
          Attempt.successful(BitVector.fromByte(OpCode.I32TruncUF64.toByte))
        case i64.ExtendSI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64ExtendSI32.toByte))
        case i64.ExtendUI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64ExtendUI32.toByte))
        case i64.TruncSF32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64TruncSF32.toByte))
        case i64.TruncUF32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64TruncUF32.toByte))
        case i64.TruncSF64 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64TruncSF64.toByte))
        case i64.TruncUF64 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64TruncUF64.toByte))
        case f32.ConvertSI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.F32ConvertSI32.toByte))
        case f32.ConvertUI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.F32ConvertUI32.toByte))
        case f32.ConvertSI64 =>
          Attempt.successful(BitVector.fromByte(OpCode.F32ConvertSI64.toByte))
        case f32.ConvertUI64 =>
          Attempt.successful(BitVector.fromByte(OpCode.F32ConvertUI64.toByte))
        case f32.DemoteF64 =>
          Attempt.successful(BitVector.fromByte(OpCode.F32DemoteF64.toByte))
        case f64.ConvertSI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.F64ConvertSI32.toByte))
        case f64.ConvertUI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.F64ConvertUI32.toByte))
        case f64.ConvertSI64 =>
          Attempt.successful(BitVector.fromByte(OpCode.F64ConvertSI64.toByte))
        case f64.ConvertUI64 =>
          Attempt.successful(BitVector.fromByte(OpCode.F64ConvertUI64.toByte))
        case f64.PromoteF32 =>
          Attempt.successful(BitVector.fromByte(OpCode.F64PromoteF32.toByte))
        case i32.ReinterpretF32 =>
          Attempt.successful(BitVector.fromByte(OpCode.I32ReinterpretF32.toByte))
        case i64.ReinterpretF64 =>
          Attempt.successful(BitVector.fromByte(OpCode.I64ReinterpretF64.toByte))
        case f32.ReinterpretI32 =>
          Attempt.successful(BitVector.fromByte(OpCode.F32ReinterpretI32.toByte))
        case f64.ReinterpretI64 =>
          Attempt.successful(BitVector.fromByte(OpCode.F64ReinterpretI64.toByte))
        case _ => throw new RuntimeException(s"This is a bug: $inst")
      }
    }

    def sizeBound: SizeBound =
      SizeBound.atLeast(8L)

  }

  private val instructions: Codec[Vector[Inst]] =
    vectorLookahead(lookahead(opcode.map(_ => ()).decodeOnly), instruction)

  val expr: Codec[Expr] =
    instructions <~ end

  def debugCodec[A](name: String, codec: Codec[A]): Codec[A] =
    new Codec[A] {
      def sizeBound = codec.sizeBound

      def encode(value: A) = {
        println(s"[$name] Encoding: $value")
        codec.encode(value).map { bits =>
          println(s"[$name] Encoded to: $bits")
          bits
        }
      }

      def decode(bits: BitVector) = {
        println(s"[$name] Decoding from: $bits")
        codec.decode(bits).map { result =>
          println(s"[$name] Decoded to: ${result.value}, remainder: ${result.remainder}")
          result
        }
      }
    }
}
