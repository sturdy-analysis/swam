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
package parser

import unresolved._
import fastparse._
import WastWhitespace._
import swam.syntax.VectorShape

import java.nio.{ByteBuffer, ByteOrder}
import scala.language.implicitConversions

object Instructions {

  import Lexical._
  import Types._

  private def label[id: P]: P[Id] =
    P(id.?.map {
      case Some(id) => SomeId(id)
      case None     => NoId
    })

  private def blockinstr[_: P]: P[Int => Inst] =
    P(
      (word("block") ~/ label ~ blocktype ~ instrs ~ word("end") ~ label)
        .map((Block.apply _).tupled)
        | (word("loop") ~/ label ~ blocktype ~ instrs ~/ word("end") ~ label)
          .map((Loop.apply _).tupled)
        | (word("if") ~/ label ~ blocktype ~ instrs ~ (word("else") ~/ label ~ instrs).? ~ word("end") ~ label)
          .map {
            case (lbl, tpe, theni, Some((elselbl, elsei)), endlbl) =>
              If(lbl, tpe, theni, elselbl, elsei, endlbl) _
            case (lbl, tpe, theni, None, endlbl) =>
              If(lbl, tpe, theni, NoId, Seq.empty, endlbl) _
          })

  private def noarginstr[_: P]: P[Int => Inst] =
    P(
      StringIn(
        "unreachable",
        "nop",
        "return",
        "drop",
        "memory.size",
        "memory.grow",
        "memory.fill",
        "memory.copy",
        "i32.clz",
        "i32.ctz",
        "i32.popcnt",
        "i32.extend8_s",
        "i32.extend16_s",
        "i32.add",
        "i32.sub",
        "i32.mul",
        "i32.div_s",
        "i32.div_u",
        "i32.rem_s",
        "i32.rem_u",
        "i32.and",
        "i32.or",
        "i32.xor",
        "i32.shl",
        "i32.shr_s",
        "i32.shr_u",
        "i32.rotl",
        "i32.rotr",
        "i64.clz",
        "i64.ctz",
        "i64.popcnt",
        "i64.extend8_s",
        "i64.extend16_s",
        "i64.extend32_s",
        "i64.add",
        "i64.sub",
        "i64.mul",
        "i64.div_s",
        "i64.div_u",
        "i64.rem_s",
        "i64.rem_u",
        "i64.and",
        "i64.or",
        "i64.xor",
        "i64.shl",
        "i64.shr_s",
        "i64.shr_u",
        "i64.rotl",
        "i64.rotr",
        "f32.abs",
        "f32.neg",
        "f32.ceil",
        "f32.floor",
        "f32.trunc",
        "f32.nearest",
        "f32.sqrt",
        "f32.add",
        "f32.sub",
        "f32.mul",
        "f32.div",
        "f32.min",
        "f32.max",
        "f32.copysign",
        "f64.abs",
        "f64.neg",
        "f64.ceil",
        "f64.floor",
        "f64.trunc",
        "f64.nearest",
        "f64.sqrt",
        "f64.add",
        "f64.sub",
        "f64.mul",
        "f64.div",
        "f64.min",
        "f64.max",
        "f64.copysign",
        "i32.eqz",
        "i32.eq",
        "i32.ne",
        "i32.lt_s",
        "i32.lt_u",
        "i32.gt_s",
        "i32.gt_u",
        "i32.le_s",
        "i32.le_u",
        "i32.ge_s",
        "i32.ge_u",
        "i64.eqz",
        "i64.eq",
        "i64.ne",
        "i64.lt_s",
        "i64.lt_u",
        "i64.gt_s",
        "i64.gt_u",
        "i64.le_s",
        "i64.le_u",
        "i64.ge_s",
        "i64.ge_u",
        "f32.eq",
        "f32.ne",
        "f32.lt",
        "f32.gt",
        "f32.le",
        "f32.ge",
        "f64.eq",
        "f64.ne",
        "f64.lt",
        "f64.gt",
        "f64.le",
        "f64.ge",
        "i32.wrap_i64",
        "i32.trunc_f32_s",
        "i32.trunc_f32_u",
        "i32.trunc_f64_s",
        "i32.trunc_f64_u",
        "i32.trunc_sat_f32_s",
        "i32.trunc_sat_f32_u",
        "i32.trunc_sat_f64_s",
        "i32.trunc_sat_f64_u",
        "i64.extend_i32_s",
        "i64.extend_i32_u",
        "i64.trunc_f32_s",
        "i64.trunc_f32_u",
        "i64.trunc_f64_s",
        "i64.trunc_f64_u",
        "i64.trunc_sat_f32_s",
        "i64.trunc_sat_f32_u",
        "i64.trunc_sat_f64_s",
        "i64.trunc_sat_f64_u",
        "f32.convert_i32_s",
        "f32.convert_i32_u",
        "f32.convert_i64_s",
        "f32.convert_i64_u",
        "f32.demote_f64",
        "f64.convert_i32_s",
        "f64.convert_i32_u",
        "f64.convert_i64_s",
        "f64.convert_i64_u",
        "f64.promote_f32",
        "i32.reinterpret_f32",
        "i64.reinterpret_f64",
        "f32.reinterpret_i32",
        "f64.reinterpret_i64",
        "ref.is_null",
        // ...
        "i8x16.splat",
        "i16x8.splat",
        "i32x4.splat",
        "i64x2.splat",
        "f32x4.splat",
        "f64x2.splat",

        "i8x16.eq",
        "i8x16.ne",
        "i8x16.lt_s",
        "i8x16.lt_u",
        "i8x16.gt_s",
        "i8x16.gt_u",
        "i8x16.le_s",
        "i8x16.le_u",
        "i8x16.ge_s",
        "i8x16.ge_u",

        "i16x8.eq",
        "i16x8.ne",
        "i16x8.lt_s",
        "i16x8.lt_u",
        "i16x8.gt_s",
        "i16x8.gt_u",
        "i16x8.le_s",
        "i16x8.le_u",
        "i16x8.ge_s",
        "i16x8.ge_u",

        "i32x4.eq",
        "i32x4.ne",
        "i32x4.lt_s",
        "i32x4.lt_u",
        "i32x4.gt_s",
        "i32x4.gt_u",
        "i32x4.le_s",
        "i32x4.le_u",
        "i32x4.ge_s",
        "i32x4.ge_u",

        "i64x2.eq",
        "i64x2.ne",
        "i64x2.lt_s",
        "i64x2.lt_u",
        "i64x2.gt_s",
        "i64x2.gt_u",
        "i64x2.le_s",
        "i64x2.le_u",
        "i64x2.ge_s",
        "i64x2.ge_u",

        "f32x4.eq",
        "f32x4.ne",
        "f32x4.lt",
        "f32x4.gt",
        "f32x4.le",
        "f32x4.ge",

        "f64x2.eq",
        "f64x2.ne",
        "f64x2.lt",
        "f64x2.gt",
        "f64x2.le",
        "f64x2.ge",
        // ...
        "i8x16.abs",
        "i8x16.neg",
        // ...
        "i8x16.add",
        // ...
        "i8x16.sub",
        // ...
        "i16x8.abs",
        "i16x8.neg",
        // ...
        "i16x8.add",
        // ...
        "i16x8.sub",
        // ...
        "i32x4.abs",
        "i32x4.neg",
        // ...
        "i32x4.add",
        // ...
        "i32x4.sub",
        // ...
        "i64x2.abs",
        "i64x2.neg",
        // ...
        "i64x2.add",
        // ...
        "i64x2.sub"
      ) ~~ !idchar).!.map(instrmap(_))

  private val instrmap = Map(
    "unreachable" -> Unreachable() _,
    "nop" -> Nop() _,
    "return" -> Return() _,
    "drop" -> Drop() _,
    "memory.size" -> MemorySize() _,
    "memory.grow" -> MemoryGrow() _,
    "memory.fill" -> MemoryFill() _,
    "memory.copy" -> MemoryCopy() _,
    "i32.clz" -> i32.Clz() _,
    "i32.ctz" -> i32.Ctz() _,
    "i32.popcnt" -> i32.Popcnt() _,
    "i32.extend8_s" -> i32.Extend8S() _,
    "i32.extend16_s" -> i32.Extend16S() _,
    "i32.add" -> i32.Add() _,
    "i32.sub" -> i32.Sub() _,
    "i32.mul" -> i32.Mul() _,
    "i32.div_s" -> i32.DivS() _,
    "i32.div_u" -> i32.DivU() _,
    "i32.rem_s" -> i32.RemS() _,
    "i32.rem_u" -> i32.RemU() _,
    "i32.and" -> i32.And() _,
    "i32.or" -> i32.Or() _,
    "i32.xor" -> i32.Xor() _,
    "i32.shl" -> i32.Shl() _,
    "i32.shr_s" -> i32.ShrS() _,
    "i32.shr_u" -> i32.ShrU() _,
    "i32.rotl" -> i32.Rotl() _,
    "i32.rotr" -> i32.Rotr() _,
    "i64.clz" -> i64.Clz() _,
    "i64.ctz" -> i64.Ctz() _,
    "i64.popcnt" -> i64.Popcnt() _,
    "i64.extend8_s" -> i64.Extend8S() _,
    "i64.extend16_s" -> i64.Extend16S() _,
    "i64.extend32_s" -> i64.Extend32S() _,
    "i64.add" -> i64.Add() _,
    "i64.sub" -> i64.Sub() _,
    "i64.mul" -> i64.Mul() _,
    "i64.div_s" -> i64.DivS() _,
    "i64.div_u" -> i64.DivU() _,
    "i64.rem_s" -> i64.RemS() _,
    "i64.rem_u" -> i64.RemU() _,
    "i64.and" -> i64.And() _,
    "i64.or" -> i64.Or() _,
    "i64.xor" -> i64.Xor() _,
    "i64.shl" -> i64.Shl() _,
    "i64.shr_s" -> i64.ShrS() _,
    "i64.shr_u" -> i64.ShrU() _,
    "i64.rotl" -> i64.Rotl() _,
    "i64.rotr" -> i64.Rotr() _,
    "f32.abs" -> f32.Abs() _,
    "f32.neg" -> f32.Neg() _,
    "f32.ceil" -> f32.Ceil() _,
    "f32.floor" -> f32.Floor() _,
    "f32.trunc" -> f32.Trunc() _,
    "f32.nearest" -> f32.Nearest() _,
    "f32.sqrt" -> f32.Sqrt() _,
    "f32.add" -> f32.Add() _,
    "f32.sub" -> f32.Sub() _,
    "f32.mul" -> f32.Mul() _,
    "f32.div" -> f32.Div() _,
    "f32.min" -> f32.Min() _,
    "f32.max" -> f32.Max() _,
    "f32.copysign" -> f32.Copysign() _,
    "f64.abs" -> f64.Abs() _,
    "f64.neg" -> f64.Neg() _,
    "f64.ceil" -> f64.Ceil() _,
    "f64.floor" -> f64.Floor() _,
    "f64.trunc" -> f64.Trunc() _,
    "f64.nearest" -> f64.Nearest() _,
    "f64.sqrt" -> f64.Sqrt() _,
    "f64.add" -> f64.Add() _,
    "f64.sub" -> f64.Sub() _,
    "f64.mul" -> f64.Mul() _,
    "f64.div" -> f64.Div() _,
    "f64.min" -> f64.Min() _,
    "f64.max" -> f64.Max() _,
    "f64.copysign" -> f64.Copysign() _,
    "i32.eqz" -> i32.Eqz() _,
    "i32.eq" -> i32.Eq() _,
    "i32.ne" -> i32.Ne() _,
    "i32.lt_s" -> i32.LtS() _,
    "i32.lt_u" -> i32.LtU() _,
    "i32.gt_s" -> i32.GtS() _,
    "i32.gt_u" -> i32.GtU() _,
    "i32.le_s" -> i32.LeS() _,
    "i32.le_u" -> i32.LeU() _,
    "i32.ge_s" -> i32.GeS() _,
    "i32.ge_u" -> i32.GeU() _,
    "i64.eqz" -> i64.Eqz() _,
    "i64.eq" -> i64.Eq() _,
    "i64.ne" -> i64.Ne() _,
    "i64.lt_s" -> i64.LtS() _,
    "i64.lt_u" -> i64.LtU() _,
    "i64.gt_s" -> i64.GtS() _,
    "i64.gt_u" -> i64.GtU() _,
    "i64.le_s" -> i64.LeS() _,
    "i64.le_u" -> i64.LeU() _,
    "i64.ge_s" -> i64.GeS() _,
    "i64.ge_u" -> i64.GeU() _,
    "f32.eq" -> f32.Eq() _,
    "f32.ne" -> f32.Ne() _,
    "f32.lt" -> f32.Lt() _,
    "f32.gt" -> f32.Gt() _,
    "f32.le" -> f32.Le() _,
    "f32.ge" -> f32.Ge() _,
    "f64.eq" -> f64.Eq() _,
    "f64.ne" -> f64.Ne() _,
    "f64.lt" -> f64.Lt() _,
    "f64.gt" -> f64.Gt() _,
    "f64.le" -> f64.Le() _,
    "f64.ge" -> f64.Ge() _,
    "i32.wrap_i64" -> i32.WrapI64() _,
    "i32.trunc_f32_s" -> i32.TruncSF32() _,
    "i32.trunc_f32_u" -> i32.TruncUF32() _,
    "i32.trunc_f64_s" -> i32.TruncSF64() _,
    "i32.trunc_f64_u" -> i32.TruncUF64() _,
    "i32.trunc_sat_f32_s" -> i32.TruncSatSF32() _,
    "i32.trunc_sat_f32_u" -> i32.TruncSatUF32() _,
    "i32.trunc_sat_f64_s" -> i32.TruncSatSF64() _,
    "i32.trunc_sat_f64_u" -> i32.TruncSatUF64() _,
    "i64.extend_i32_s" -> i64.ExtendSI32() _,
    "i64.extend_i32_u" -> i64.ExtendUI32() _,
    "i64.trunc_f32_s" -> i64.TruncSF32() _,
    "i64.trunc_f32_u" -> i64.TruncUF32() _,
    "i64.trunc_f64_s" -> i64.TruncSF64() _,
    "i64.trunc_f64_u" -> i64.TruncUF64() _,
    "i64.trunc_sat_f32_s" -> i64.TruncSatSF32() _,
    "i64.trunc_sat_f32_u" -> i64.TruncSatUF32() _,
    "i64.trunc_sat_f64_s" -> i64.TruncSatSF64() _,
    "i64.trunc_sat_f64_u" -> i64.TruncSatUF64() _,
    "f32.convert_i32_s" -> f32.ConvertSI32() _,
    "f32.convert_i32_u" -> f32.ConvertUI32() _,
    "f32.convert_i64_s" -> f32.ConvertSI64() _,
    "f32.convert_i64_u" -> f32.ConvertUI64() _,
    "f32.demote_f64" -> f32.DemoteF64() _,
    "f64.convert_i32_s" -> f64.ConvertSI32() _,
    "f64.convert_i32_u" -> f64.ConvertUI32() _,
    "f64.convert_i64_s" -> f64.ConvertSI64() _,
    "f64.convert_i64_u" -> f64.ConvertUI64() _,
    "f64.promote_f32" -> f64.PromoteF32() _,
    "i32.reinterpret_f32" -> i32.ReinterpretF32() _,
    "i64.reinterpret_f64" -> i64.ReinterpretF64() _,
    "f32.reinterpret_i32" -> f32.ReinterpretI32() _,
    "f64.reinterpret_i64" -> f64.ReinterpretI64() _,
    "ref.is_null" -> RefIsNull() _,

    // ...

    "i8x16.splat" -> v128.Splat(VectorShape.i8x16) _,
    "i16x8.splat" -> v128.Splat(VectorShape.i16x8) _,
    "i32x4.splat" -> v128.Splat(VectorShape.i32x4) _,
    "i64x2.splat" -> v128.Splat(VectorShape.i64x2) _,
    "f32x4.splat" -> v128.Splat(VectorShape.f32x4) _,
    "f64x2.splat" -> v128.Splat(VectorShape.f64x2) _,

    "i8x16.eq" -> v128.IEq(VectorShape.i8x16) _,
    "i8x16.ne" -> v128.INe(VectorShape.i8x16) _,
    "i8x16.lt_s" -> v128.ILtS(VectorShape.i8x16) _,
    "i8x16.lt_u" -> v128.ILtU(VectorShape.i8x16) _,
    "i8x16.gt_s" -> v128.IGtS(VectorShape.i8x16) _,
    "i8x16.gt_u" -> v128.IGtU(VectorShape.i8x16) _,
    "i8x16.le_s" -> v128.ILeS(VectorShape.i8x16) _,
    "i8x16.le_u" -> v128.ILeU(VectorShape.i8x16) _,
    "i8x16.ge_s" -> v128.IGeS(VectorShape.i8x16) _,
    "i8x16.ge_u" -> v128.IGeU(VectorShape.i8x16) _,

    "i16x8.eq" -> v128.IEq(VectorShape.i16x8) _,
    "i16x8.ne" -> v128.INe(VectorShape.i16x8) _,
    "i16x8.lt_s" -> v128.ILtS(VectorShape.i16x8) _,
    "i16x8.lt_u" -> v128.ILtU(VectorShape.i16x8) _,
    "i16x8.gt_s" -> v128.IGtS(VectorShape.i16x8) _,
    "i16x8.gt_u" -> v128.IGtU(VectorShape.i16x8) _,
    "i16x8.le_s" -> v128.ILeS(VectorShape.i16x8) _,
    "i16x8.le_u" -> v128.ILeU(VectorShape.i16x8) _,
    "i16x8.ge_s" -> v128.IGeS(VectorShape.i16x8) _,
    "i16x8.ge_u" -> v128.IGeU(VectorShape.i16x8) _,

    "i32x4.eq" -> v128.IEq(VectorShape.i32x4) _,
    "i32x4.ne" -> v128.INe(VectorShape.i32x4) _,
    "i32x4.lt_s" -> v128.ILtS(VectorShape.i32x4) _,
    "i32x4.lt_u" -> v128.ILtU(VectorShape.i32x4) _,
    "i32x4.gt_s" -> v128.IGtS(VectorShape.i32x4) _,
    "i32x4.gt_u" -> v128.IGtU(VectorShape.i32x4) _,
    "i32x4.le_s" -> v128.ILeS(VectorShape.i32x4) _,
    "i32x4.le_u" -> v128.ILeU(VectorShape.i32x4) _,
    "i32x4.ge_s" -> v128.IGeS(VectorShape.i32x4) _,
    "i32x4.ge_u" -> v128.IGeU(VectorShape.i32x4) _,

    "i64x2.eq" -> v128.IEq(VectorShape.i64x2) _,
    "i64x2.ne" -> v128.INe(VectorShape.i64x2) _,
    "i64x2.lt_s" -> v128.ILtS(VectorShape.i64x2) _,
    "i64x2.lt_u" -> v128.ILtU(VectorShape.i64x2) _,
    "i64x2.gt_s" -> v128.IGtS(VectorShape.i64x2) _,
    "i64x2.gt_u" -> v128.IGtU(VectorShape.i64x2) _,
    "i64x2.le_s" -> v128.ILeS(VectorShape.i64x2) _,
    "i64x2.le_u" -> v128.ILeU(VectorShape.i64x2) _,
    "i64x2.ge_s" -> v128.IGeS(VectorShape.i64x2) _,
    "i64x2.ge_u" -> v128.IGeU(VectorShape.i64x2) _,

    "f32x4.eq" -> v128.FEq(VectorShape.f32x4) _,
    "f32x4.ne" -> v128.FNe(VectorShape.f32x4) _,
    "f32x4.lt" -> v128.FLt(VectorShape.f32x4) _,
    "f32x4.gt" -> v128.FGt(VectorShape.f32x4) _,
    "f32x4.le" -> v128.FLe(VectorShape.f32x4) _,
    "f32x4.ge" -> v128.FGe(VectorShape.f32x4) _,

    "f64x2.eq" -> v128.FEq(VectorShape.f64x2) _,
    "f64x2.ne" -> v128.FNe(VectorShape.f64x2) _,
    "f64x2.lt" -> v128.FLt(VectorShape.f64x2) _,
    "f64x2.gt" -> v128.FGt(VectorShape.f64x2) _,
    "f64x2.le" -> v128.FLe(VectorShape.f64x2) _,
    "f64x2.ge" -> v128.FGe(VectorShape.f64x2) _,

    "i8x16.abs" -> v128.Abs(VectorShape.i8x16) _,
    "i8x16.neg" -> v128.Neg(VectorShape.i8x16) _,
    // ...
    "i8x16.add" -> v128.Add(VectorShape.i8x16) _,
    // ...
    "i8x16.sub" -> v128.Sub(VectorShape.i8x16) _,

    // ...

    "i16x8.abs" -> v128.Abs(VectorShape.i16x8) _,
    "i16x8.neg" -> v128.Neg(VectorShape.i16x8) _,
    // ...
    "i16x8.add" -> v128.Add(VectorShape.i16x8) _,
    // ...
    "i16x8.sub" -> v128.Sub(VectorShape.i16x8) _,

    // ...

    "i32x4.abs" -> v128.Abs(VectorShape.i32x4) _,
    "i32x4.neg" -> v128.Neg(VectorShape.i32x4) _,
    // ...
    "i32x4.add" -> v128.Add(VectorShape.i32x4) _,
    // ...
    "i32x4.sub" -> v128.Sub(VectorShape.i32x4) _,

    // ...

    "i64x2.abs" -> v128.Abs(VectorShape.i64x2) _,
    "i64x2.neg" -> v128.Neg(VectorShape.i64x2) _,
    // ...
    "i64x2.add" -> v128.Add(VectorShape.i64x2) _,
    // ...
    "i64x2.sub" -> v128.Sub(VectorShape.i64x2) _,

  )

  private def plaininstr[_: P]: P[Int => Inst] = {
    P(
      noarginstr
        | word("br") ~/ index.map(Br(_) _)
        | word("br_if") ~/ index.map(BrIf(_) _)
        | word("br_table") ~/ index.rep(1).map(ls => BrTable(ls.init.toVector, ls.last) _)
        | word("call") ~/ index.map(Call(_) _)
        | word("call_indirect") ~/ (optionalIndex ~ typeuse).map((CallIndirect.apply  _).tupled)
        | word("local.get") ~/ index.map(LocalGet(_) _)
        | word("local.set") ~/ index.map(LocalSet(_) _)
        | word("local.tee") ~/ index.map(LocalTee(_) _)
        | word("global.get") ~/ index.map(GlobalGet(_) _)
        | word("global.set") ~/ index.map(GlobalSet(_) _)
        | word("table.get") ~/ optionalIndex.map(TableGet(_) _)
        | word("table.set") ~/ optionalIndex.map(TableSet(_) _)
        | word("table.size") ~/ optionalIndex.map(TableSize(_) _)
        | word("table.grow") ~/ optionalIndex.map(TableGrow(_) _)
        | word("table.fill") ~/ optionalIndex.map(TableFill(_) _)
        | word("table.copy") ~/ (optionalIndex ~ optionalIndex).map((TableCopy.apply _).tupled)
        | word("table.init") ~/ P(
          (index ~ index).map { case (tbl, elem) => (tbl, elem) } |
            index.map(elem => (Left(0): Index, elem))
        ).map {
          case (tableIdx, elemIdx) => TableInit(tableIdx, elemIdx) _
        }
        | word("ref.null") ~/ (tag("func") | tag("extern")).map {
          case "func" => RefNull(ReferenceType.FuncRef) _
          case "extern" => RefNull(ReferenceType.ExternRef) _
        }
        | word("ref.func") ~/ index.map(RefFunc(_) _)
        | word("ref.extern") ~/ index.map(RefExtern(_) _)
        | word ("select") ~/ results.map(Select(_) _)
        | word("elem.drop") ~/ index.map(ElemDrop(_) _)
        | word("memory.init") ~/ index.map(MemoryInit(_) _)
        | word("data.drop") ~/ index.map(DataDrop(_) _)
        | word("i32.load") ~/ memarg4.map((i32.Load.apply _).tupled)
        | word("i64.load") ~/ memarg8.map((i64.Load.apply _).tupled)
        | word("f32.load") ~/ memarg4.map((f32.Load.apply _).tupled)
        | word("f64.load") ~/ memarg8.map((f64.Load.apply _).tupled)
        | word("i32.load8_s") ~/ memarg1.map((i32.Load8S.apply _).tupled)
        | word("i32.load8_u") ~/ memarg1.map((i32.Load8U.apply _).tupled)
        | word("i32.load16_s") ~/ memarg2.map((i32.Load16S.apply _).tupled)
        | word("i32.load16_u") ~/ memarg2.map((i32.Load16U.apply _).tupled)
        | word("i64.load8_s") ~/ memarg1.map((i64.Load8S.apply _).tupled)
        | word("i64.load8_u") ~/ memarg1.map((i64.Load8U.apply _).tupled)
        | word("i64.load16_s") ~/ memarg2.map((i64.Load16S.apply _).tupled)
        | word("i64.load16_u") ~/ memarg2.map((i64.Load16U.apply _).tupled)
        | word("i64.load32_s") ~/ memarg4.map((i64.Load32S.apply _).tupled)
        | word("i64.load32_u") ~/ memarg4.map((i64.Load32U.apply _).tupled)
        | word("i32.store") ~/ memarg4.map((i32.Store.apply _).tupled)
        | word("i64.store") ~/ memarg8.map((i64.Store.apply _).tupled)
        | word("f32.store") ~/ memarg4.map((f32.Store.apply _).tupled)
        | word("f64.store") ~/ memarg8.map((f64.Store.apply _).tupled)
        | word("i32.store8") ~/ memarg1.map((i32.Store8.apply _).tupled)
        | word("i32.store16") ~/ memarg2.map((i32.Store16.apply _).tupled)
        | word("i64.store8") ~/ memarg1.map((i64.Store8.apply _).tupled)
        | word("i64.store16") ~/ memarg2.map((i64.Store16.apply _).tupled)
        | word("i64.store32") ~/ memarg4.map((i64.Store32.apply _).tupled)
        | word("i32.const") ~/ int32.map(i32.Const(_) _)
        | word("i64.const") ~/ int64.map(i64.Const(_) _)
        | word("f32.const") ~/ float32.map(f32.Const(_) _)
        | word("f64.const") ~/ float64.map(f64.Const(_) _)
        // ...
        | word("v128.const") ~/ v128Const
        // ...
        | word("i8x16.extract_lane_s") ~/ uint8.map(v128.ExtractLaneS(_, VectorShape.i8x16) _)
        | word("i8x16.extract_lane_u") ~/ uint8.map(v128.ExtractLaneU(_, VectorShape.i8x16) _)
        | word("i8x16.replace_lane") ~/ uint8.map(v128.ReplaceLane(_, VectorShape.i8x16) _)
        | word("i16x8.extract_lane_s") ~/ uint8.map(v128.ExtractLaneS(_, VectorShape.i16x8) _)
        | word("i16x8.extract_lane_u") ~/ uint8.map(v128.ExtractLaneU(_, VectorShape.i16x8) _)
        | word("i16x8.replace_lane") ~/ uint8.map(v128.ReplaceLane(_, VectorShape.i16x8) _)
        | word("i32x4.extract_lane") ~/ uint8.map(v128.ExtractLane(_, VectorShape.i32x4) _)
        | word("i32x4.replace_lane") ~/ uint8.map(v128.ReplaceLane(_, VectorShape.i32x4) _)
        | word("i64x2.extract_lane") ~/ uint8.map(v128.ExtractLane(_, VectorShape.i64x2) _)
        | word("i64x2.replace_lane") ~/ uint8.map(v128.ReplaceLane(_, VectorShape.i64x2) _)
        | word("f32x4.extract_lane") ~/ uint8.map(v128.ExtractLane(_, VectorShape.f32x4) _)
        | word("f32x4.replace_lane") ~/ uint8.map(v128.ReplaceLane(_, VectorShape.f32x4) _)
        | word("f64x2.extract_lane") ~/ uint8.map(v128.ExtractLane(_, VectorShape.f64x2) _)
        | word("f64x2.replace_lane") ~/ uint8.map(v128.ReplaceLane(_, VectorShape.f64x2) _)
    )
  }

  implicit def i16ToBytes(n: Short): Array[Byte] = ByteBuffer.allocate(2).order(ByteOrder.LITTLE_ENDIAN).putShort(n).array()
  implicit def i32ToBytes(n: Int): Array[Byte] = ByteBuffer.allocate(4).order(ByteOrder.LITTLE_ENDIAN).putInt(n).array()
  implicit def i64ToBytes(n: Long): Array[Byte] = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN).putLong(n).array()
  implicit def f32ToBytes(n: Float): Array[Byte] = ByteBuffer.allocate(4).order(ByteOrder.LITTLE_ENDIAN).putFloat(n).array()
  implicit def f64ToBytes(n: Double): Array[Byte] = ByteBuffer.allocate(8).order(ByteOrder.LITTLE_ENDIAN).putDouble(n).array()


  private def bytesFrom[A](v: Seq[A])(implicit ev: A => Array[Byte]): Vector[Byte] =
    v.flatMap(ev(_).toIndexedSeq).reverse.toVector

  def v128Const[_: P]: P[Int => v128.Const] = P(
      ("i8x16"  ~/ int8.rep(exactly = 16).map(v => v128.Const(v.reverse.toVector, VectorShape.i8x16) _)) |
        ("i16x8"  ~/ int16.rep(exactly = 8).map(v => v128.Const(bytesFrom(v), VectorShape.i16x8) _)) |
        ("i32x4"  ~/ int32.rep(exactly = 4).map(v => v128.Const(bytesFrom(v), VectorShape.i32x4) _)) |
        ("i64x2"  ~/ int64.rep(exactly = 2).map(v => v128.Const(bytesFrom(v), VectorShape.i64x2) _)) |
        ("f32x4"  ~/ float32.rep(exactly = 4).map(v => v128.Const(bytesFrom(v), VectorShape.f32x4) _)) |
        ("f64x2"  ~/ float64.rep(exactly = 2).map(v => v128.Const(bytesFrom(v), VectorShape.f64x2) _))
  )



  private def memarg[_: P](n: Int): P[(Int, Int)] =
    P((("offset=" ~~ uint32).?.map(_.getOrElse(0)) ~ ("align=" ~~ uint32).?.map(a => log2(a.getOrElse(n)))).map(_.swap))

  private def memarg1[_: P] = P(memarg(1))
  private def memarg2[_: P] = P(memarg(2))
  private def memarg4[_: P] = P(memarg(4))
  private def memarg8[_: P] = P(memarg(8))

  private def log2(n: Int) =
    31 - Integer.numberOfLeadingZeros(n)

  def instr[_: P]: P[Inst] =
    P((Index ~ (blockinstr | plaininstr)).map { case (idx, i) => i(idx) })

  def foldedinstr[_: P]: P[Seq[Inst]] =
    P(
      ("(" ~/ (Index ~ (NoCut(plaininstr ~ foldedinstr.rep.map(_.flatten))
        | ((word("block") ~/ label ~ blocktype ~ instrs)
          .map { case (lbl, tpe, is) => Block(lbl, tpe, is, NoId) _ } ~ Pass(Seq.empty))
        | ((word("loop") ~/ label ~ blocktype ~ instrs)
          .map { case (lbl, tpe, is) => Loop(lbl, tpe, is, NoId) _ } ~ Pass(Seq.empty))
        | (word("if") ~/ label ~ blocktype ~ NoCut(foldedinstr).rep
          .map(_.flatten) ~ "(" ~ word("then") ~ instrs ~ ")" ~ ("(" ~ word("else") ~/ instrs ~ ")").?)
          .map {
            case (lbl, tpe, is, theni, Some(elsei)) =>
              (If(lbl, tpe, theni, NoId, elsei, NoId) _, is)
            case (lbl, tpe, is, theni, None) =>
              (If(lbl, tpe, theni, NoId, Seq.empty, NoId) _, is)
          })) ~ ")").map {
        case (idx, (i, is)) => is :+ i(idx)
      })

  def instrs[_: P]: P[Seq[Inst]] =
    P((instr.rep(1) | foldedinstr).rep.map(_.flatten))

  def expr[_: P]: P[Expr] =
    P(instrs)

  def elemExpr[_: P]: P[Expr] = {
    P("(" ~ word("item").? ~ (instr.rep(1) | foldedinstr).rep(1).map(_.flatten) ~ ")")
  }
}
