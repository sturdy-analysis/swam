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

import unresolved._
import swam.{syntax => r}
import binary.custom._
import cats.MonadError
import cats.implicits._
import fs2.Stream
import scodec._
import scodec.bits._
import swam.syntax.DataMode.{Active, Passive}
import swam.syntax.{ElemMode, VectorFShape, VectorHalfType, VectorIShape, VectorMemoryShape, VectorSigned, VectorSplatShape, VectorZeroShape}

import scala.annotation.tailrec
import scala.collection.immutable.VectorBuilder

/** Implements text module resolution as per the specification.
  *  All indices and names are checked for existence and replaced by the index in
  *  the loaded module.
  */
class Resolver[F[_]](implicit F: MonadError[F, Throwable]) {

  private def resolveAll(instrs: Seq[Inst],
                         ctx: ResolverContext,
                         debug: Boolean): F[(Vector[r.Inst], ResolverContext)] =
    F.tailRecM((instrs, ctx, new VectorBuilder[r.Inst])) {
      case (Seq(), ctx, acc) => F.pure(Right((acc.result(), ctx)))
      case (Seq(i, rest @ _*), ctx, acc) =>
        resolve(i, ctx, debug).map { case (i, ctx) => Left((rest, ctx, acc += i)) }
    }


  /** Resolves an instruction.
    *  The references to all declared elements are replaced by their index
    *  in the module.
    */
  def resolve(instr: Inst, ctx: ResolverContext, debug: Boolean): F[(r.Inst, ResolverContext)] =
    instr match {
      case i32.Const(v: Int)          => F.pure((r.i32.Const(v), ctx))
      case i32.Clz()                  => F.pure((r.i32.Clz, ctx))
      case i32.Ctz()                  => F.pure((r.i32.Ctz, ctx))
      case i32.Popcnt()               => F.pure((r.i32.Popcnt, ctx))
      case i32.Extend8S()             => F.pure((r.i32.Extend8S, ctx))
      case i32.Extend16S()            => F.pure((r.i32.Extend16S, ctx))
      case i32.Add()                  => F.pure((r.i32.Add, ctx))
      case i32.Sub()                  => F.pure((r.i32.Sub, ctx))
      case i32.Mul()                  => F.pure((r.i32.Mul, ctx))
      case i32.DivS()                 => F.pure((r.i32.DivS, ctx))
      case i32.DivU()                 => F.pure((r.i32.DivU, ctx))
      case i32.RemS()                 => F.pure((r.i32.RemS, ctx))
      case i32.RemU()                 => F.pure((r.i32.RemU, ctx))
      case i32.And()                  => F.pure((r.i32.And, ctx))
      case i32.Or()                   => F.pure((r.i32.Or, ctx))
      case i32.Xor()                  => F.pure((r.i32.Xor, ctx))
      case i32.Shl()                  => F.pure((r.i32.Shl, ctx))
      case i32.ShrS()                 => F.pure((r.i32.ShrS, ctx))
      case i32.ShrU()                 => F.pure((r.i32.ShrU, ctx))
      case i32.Rotl()                 => F.pure((r.i32.Rotl, ctx))
      case i32.Rotr()                 => F.pure((r.i32.Rotr, ctx))
      case i32.Eqz()                  => F.pure((r.i32.Eqz, ctx))
      case i32.Eq()                   => F.pure((r.i32.Eq, ctx))
      case i32.Ne()                   => F.pure((r.i32.Ne, ctx))
      case i32.LtS()                  => F.pure((r.i32.LtS, ctx))
      case i32.LtU()                  => F.pure((r.i32.LtU, ctx))
      case i32.GtS()                  => F.pure((r.i32.GtS, ctx))
      case i32.GtU()                  => F.pure((r.i32.GtU, ctx))
      case i32.LeS()                  => F.pure((r.i32.LeS, ctx))
      case i32.LeU()                  => F.pure((r.i32.LeU, ctx))
      case i32.GeS()                  => F.pure((r.i32.GeS, ctx))
      case i32.GeU()                  => F.pure((r.i32.GeU, ctx))
      case i32.WrapI64()              => F.pure((r.i32.WrapI64, ctx))
      case i32.TruncSF32()            => F.pure((r.i32.TruncSF32, ctx))
      case i32.TruncUF32()            => F.pure((r.i32.TruncUF32, ctx))
      case i32.TruncSF64()            => F.pure((r.i32.TruncSF64, ctx))
      case i32.TruncUF64()            => F.pure((r.i32.TruncUF64, ctx))
      case i32.TruncSatSF32()         => F.pure((r.i32.TruncSatSF32, ctx))
      case i32.TruncSatUF32()         => F.pure((r.i32.TruncSatUF32, ctx))
      case i32.TruncSatSF64()         => F.pure((r.i32.TruncSatSF64, ctx))
      case i32.TruncSatUF64()         => F.pure((r.i32.TruncSatUF64, ctx))
      case i32.ReinterpretF32()       => F.pure((r.i32.ReinterpretF32, ctx))
      case i32.Load(align, offset)    => F.pure((r.i32.Load(align, offset), ctx))
      case i32.Store(align, offset)   => F.pure((r.i32.Store(align, offset), ctx))
      case i32.Load8S(align, offset)  => F.pure((r.i32.Load8S(align, offset), ctx))
      case i32.Load8U(align, offset)  => F.pure((r.i32.Load8U(align, offset), ctx))
      case i32.Load16S(align, offset) => F.pure((r.i32.Load16S(align, offset), ctx))
      case i32.Load16U(align, offset) => F.pure((r.i32.Load16U(align, offset), ctx))
      case i32.Store8(align, offset)  => F.pure((r.i32.Store8(align, offset), ctx))
      case i32.Store16(align, offset) => F.pure((r.i32.Store16(align, offset), ctx))
      case i64.Const(v)               => F.pure((r.i64.Const(v), ctx))
      case i64.Clz()                  => F.pure((r.i64.Clz, ctx))
      case i64.Ctz()                  => F.pure((r.i64.Ctz, ctx))
      case i64.Popcnt()               => F.pure((r.i64.Popcnt, ctx))
      case i64.Extend8S()             => F.pure((r.i64.Extend8S, ctx))
      case i64.Extend16S()            => F.pure((r.i64.Extend16S, ctx))
      case i64.Extend32S()            => F.pure((r.i64.Extend32S, ctx))
      case i64.Add()                  => F.pure((r.i64.Add, ctx))
      case i64.Sub()                  => F.pure((r.i64.Sub, ctx))
      case i64.Mul()                  => F.pure((r.i64.Mul, ctx))
      case i64.DivS()                 => F.pure((r.i64.DivS, ctx))
      case i64.DivU()                 => F.pure((r.i64.DivU, ctx))
      case i64.RemS()                 => F.pure((r.i64.RemS, ctx))
      case i64.RemU()                 => F.pure((r.i64.RemU, ctx))
      case i64.And()                  => F.pure((r.i64.And, ctx))
      case i64.Or()                   => F.pure((r.i64.Or, ctx))
      case i64.Xor()                  => F.pure((r.i64.Xor, ctx))
      case i64.Shl()                  => F.pure((r.i64.Shl, ctx))
      case i64.ShrS()                 => F.pure((r.i64.ShrS, ctx))
      case i64.ShrU()                 => F.pure((r.i64.ShrU, ctx))
      case i64.Rotl()                 => F.pure((r.i64.Rotl, ctx))
      case i64.Rotr()                 => F.pure((r.i64.Rotr, ctx))
      case i64.Eqz()                  => F.pure((r.i64.Eqz, ctx))
      case i64.Eq()                   => F.pure((r.i64.Eq, ctx))
      case i64.Ne()                   => F.pure((r.i64.Ne, ctx))
      case i64.LtS()                  => F.pure((r.i64.LtS, ctx))
      case i64.LtU()                  => F.pure((r.i64.LtU, ctx))
      case i64.GtS()                  => F.pure((r.i64.GtS, ctx))
      case i64.GtU()                  => F.pure((r.i64.GtU, ctx))
      case i64.LeS()                  => F.pure((r.i64.LeS, ctx))
      case i64.LeU()                  => F.pure((r.i64.LeU, ctx))
      case i64.GeS()                  => F.pure((r.i64.GeS, ctx))
      case i64.GeU()                  => F.pure((r.i64.GeU, ctx))
      case i64.ExtendSI32()           => F.pure((r.i64.ExtendSI32, ctx))
      case i64.ExtendUI32()           => F.pure((r.i64.ExtendUI32, ctx))
      case i64.TruncSF32()            => F.pure((r.i64.TruncSF32, ctx))
      case i64.TruncUF32()            => F.pure((r.i64.TruncUF32, ctx))
      case i64.TruncSF64()            => F.pure((r.i64.TruncSF64, ctx))
      case i64.TruncUF64()            => F.pure((r.i64.TruncUF64, ctx))
      case i64.TruncSatSF32()         => F.pure((r.i64.TruncSatSF32, ctx))
      case i64.TruncSatUF32()         => F.pure((r.i64.TruncSatUF32, ctx))
      case i64.TruncSatSF64()         => F.pure((r.i64.TruncSatSF64, ctx))
      case i64.TruncSatUF64()         => F.pure((r.i64.TruncSatUF64, ctx))
      case i64.ReinterpretF64()       => F.pure((r.i64.ReinterpretF64, ctx))
      case i64.Load(align, offset)    => F.pure((r.i64.Load(align, offset), ctx))
      case i64.Store(align, offset)   => F.pure((r.i64.Store(align, offset), ctx))
      case i64.Load8S(align, offset)  => F.pure((r.i64.Load8S(align, offset), ctx))
      case i64.Load8U(align, offset)  => F.pure((r.i64.Load8U(align, offset), ctx))
      case i64.Load16S(align, offset) => F.pure((r.i64.Load16S(align, offset), ctx))
      case i64.Load16U(align, offset) => F.pure((r.i64.Load16U(align, offset), ctx))
      case i64.Load32S(align, offset) => F.pure((r.i64.Load32S(align, offset), ctx))
      case i64.Load32U(align, offset) => F.pure((r.i64.Load32U(align, offset), ctx))
      case i64.Store8(align, offset)  => F.pure((r.i64.Store8(align, offset), ctx))
      case i64.Store16(align, offset) => F.pure((r.i64.Store16(align, offset), ctx))
      case i64.Store32(align, offset) => F.pure((r.i64.Store32(align, offset), ctx))
      case f32.Const(v)               => F.pure((r.f32.Const(v), ctx))
      case f32.Abs()                  => F.pure((r.f32.Abs, ctx))
      case f32.Neg()                  => F.pure((r.f32.Neg, ctx))
      case f32.Sqrt()                 => F.pure((r.f32.Sqrt, ctx))
      case f32.Ceil()                 => F.pure((r.f32.Ceil, ctx))
      case f32.Floor()                => F.pure((r.f32.Floor, ctx))
      case f32.Trunc()                => F.pure((r.f32.Trunc, ctx))
      case f32.Nearest()              => F.pure((r.f32.Nearest, ctx))
      case f32.Add()                  => F.pure((r.f32.Add, ctx))
      case f32.Sub()                  => F.pure((r.f32.Sub, ctx))
      case f32.Mul()                  => F.pure((r.f32.Mul, ctx))
      case f32.Div()                  => F.pure((r.f32.Div, ctx))
      case f32.Min()                  => F.pure((r.f32.Min, ctx))
      case f32.Max()                  => F.pure((r.f32.Max, ctx))
      case f32.Copysign()             => F.pure((r.f32.Copysign, ctx))
      case f32.Eq()                   => F.pure((r.f32.Eq, ctx))
      case f32.Ne()                   => F.pure((r.f32.Ne, ctx))
      case f32.Lt()                   => F.pure((r.f32.Lt, ctx))
      case f32.Gt()                   => F.pure((r.f32.Gt, ctx))
      case f32.Le()                   => F.pure((r.f32.Le, ctx))
      case f32.Ge()                   => F.pure((r.f32.Ge, ctx))
      case f32.DemoteF64()            => F.pure((r.f32.DemoteF64, ctx))
      case f32.ConvertSI32()          => F.pure((r.f32.ConvertSI32, ctx))
      case f32.ConvertUI32()          => F.pure((r.f32.ConvertUI32, ctx))
      case f32.ConvertSI64()          => F.pure((r.f32.ConvertSI64, ctx))
      case f32.ConvertUI64()          => F.pure((r.f32.ConvertUI64, ctx))
      case f32.ReinterpretI32()       => F.pure((r.f32.ReinterpretI32, ctx))
      case f32.Load(align, offset)    => F.pure((r.f32.Load(align, offset), ctx))
      case f32.Store(align, offset)   => F.pure((r.f32.Store(align, offset), ctx))
      case f64.Const(v)               => F.pure((r.f64.Const(v), ctx))
      case f64.Abs()                  => F.pure((r.f64.Abs, ctx))
      case f64.Neg()                  => F.pure((r.f64.Neg, ctx))
      case f64.Sqrt()                 => F.pure((r.f64.Sqrt, ctx))
      case f64.Ceil()                 => F.pure((r.f64.Ceil, ctx))
      case f64.Floor()                => F.pure((r.f64.Floor, ctx))
      case f64.Trunc()                => F.pure((r.f64.Trunc, ctx))
      case f64.Nearest()              => F.pure((r.f64.Nearest, ctx))
      case f64.Add()                  => F.pure((r.f64.Add, ctx))
      case f64.Sub()                  => F.pure((r.f64.Sub, ctx))
      case f64.Mul()                  => F.pure((r.f64.Mul, ctx))
      case f64.Div()                  => F.pure((r.f64.Div, ctx))
      case f64.Min()                  => F.pure((r.f64.Min, ctx))
      case f64.Max()                  => F.pure((r.f64.Max, ctx))
      case f64.Copysign()             => F.pure((r.f64.Copysign, ctx))
      case f64.Eq()                   => F.pure((r.f64.Eq, ctx))
      case f64.Ne()                   => F.pure((r.f64.Ne, ctx))
      case f64.Lt()                   => F.pure((r.f64.Lt, ctx))
      case f64.Gt()                   => F.pure((r.f64.Gt, ctx))
      case f64.Le()                   => F.pure((r.f64.Le, ctx))
      case f64.Ge()                   => F.pure((r.f64.Ge, ctx))
      case f64.PromoteF32()           => F.pure((r.f64.PromoteF32, ctx))
      case f64.ConvertSI32()          => F.pure((r.f64.ConvertSI32, ctx))
      case f64.ConvertUI32()          => F.pure((r.f64.ConvertUI32, ctx))
      case f64.ConvertSI64()          => F.pure((r.f64.ConvertSI64, ctx))
      case f64.ConvertUI64()          => F.pure((r.f64.ConvertUI64, ctx))
      case f64.ReinterpretI64()       => F.pure((r.f64.ReinterpretI64, ctx))
      case f64.Load(align, offset)    => F.pure((r.f64.Load(align, offset), ctx))
      case f64.Store(align, offset)   => F.pure((r.f64.Store(align, offset), ctx))
      case Drop()                     => F.pure((r.Drop, ctx))
      case Select(returns)            => if (returns.isEmpty) F.pure((r.Select, ctx)) else F.pure((r.SelectReturns(returns), ctx))
      case LocalGet(idx)              => resolveIndex(idx, instr.pos, ctx.locals, "local").map(idx => (r.LocalGet(idx), ctx))
      case LocalSet(idx)              => resolveIndex(idx, instr.pos, ctx.locals, "local").map(idx => (r.LocalSet(idx), ctx))
      case LocalTee(idx)              => resolveIndex(idx, instr.pos, ctx.locals, "local").map(idx => (r.LocalTee(idx), ctx))
      case GlobalGet(idx)             => resolveIndex(idx, instr.pos, ctx.globals, "global").map(idx => (r.GlobalGet(idx), ctx))
      case GlobalSet(idx)             => resolveIndex(idx, instr.pos, ctx.globals, "global").map(idx => (r.GlobalSet(idx), ctx))
      case TableGet(idx)              => resolveIndex(idx, instr.pos, ctx.tables, "table").map(idx => (r.TableGet(idx), ctx))
      case TableSet(idx)              => resolveIndex(idx, instr.pos, ctx.tables, "table").map(idx => (r.TableSet(idx), ctx))
      case TableSize(idx)             => resolveIndex(idx, instr.pos, ctx.tables, "table").map(idx => (r.TableSize(idx), ctx))
      case TableGrow(idx)             => resolveIndex(idx, instr.pos, ctx.tables, "table").map(idx => (r.TableGrow(idx), ctx))
      case TableFill(idx)             => resolveIndex(idx, instr.pos, ctx.tables, "table").map(idx => (r.TableFill(idx), ctx))
      case TableCopy(idx1, idx2)      => resolveIndices(Seq(idx1, idx2), instr.pos, ctx.tables, "table").map { case
        Vector(tableIdx1, tableIdx2) => (r.TableCopy(tableIdx1, tableIdx2), ctx)
      }
      case TableInit(idx1, idx2) => {
        val tabIndex = resolveIndex(idx1, instr.pos, ctx.tables, "table")
        val elemIndex = resolveIndex(idx2, instr.pos, ctx.elems, "elem")
        for {
          tabIdx <- tabIndex
          elemIdx <- elemIndex
        } yield (r.TableInit(elemIdx, tabIdx), ctx)
      }
      case RefNull(t) => F.pure((r.RefNull(t), ctx))
      case RefIsNull()                => F.pure((r.RefIsNull, ctx))
      case RefFunc(idx) => resolveIndex(idx, instr.pos, ctx.funcs, "function").map(idx => (r.RefFunc(idx), ctx))
      case RefExtern(idx) => resolveIndex(idx, instr.pos, ctx.tables, "ref").map(idx => (r.RefExtern(idx), ctx))
      case ElemDrop(idx) => resolveIndex(idx, instr.pos, ctx.elems, "elem").map(idx => (r.ElemDrop(idx), ctx))
      case MemorySize()               => F.pure((r.MemorySize, ctx))
      case MemoryGrow()               => F.pure((r.MemoryGrow, ctx))
      case MemoryFill()               => F.pure((r.MemoryFill, ctx))
      case MemoryCopy()               => F.pure((r.MemoryCopy, ctx))
      case MemoryInit(idx)            => resolveIndex(idx, instr.pos, ctx.data, "data").map(idx => (r.MemoryInit(idx), ctx))
      case DataDrop(idx)              => resolveIndex(idx, instr.pos, ctx.data, "data").map(idx => (r.DataDrop(idx), ctx))
      case Nop()                      => F.pure((r.Nop, ctx))
      case Unreachable()              => F.pure((r.Unreachable, ctx))
      case Block(label, TypeUse(tpe, params, result), is, endlabel) =>
        resolveTypeUse(tpe, params, result, ctx, instr.pos).flatMap {
          case (idx, ctx1) =>
            resolveBlock(label,
                         BlockType.FunctionType(idx),
                         is,
                         endlabel,
                         ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs),
                         instr.pos,
                         debug)
        }
      case Loop(label, tu @ TypeUse(tpe, params, result), is, endlabel) =>
        resolveTypeUse(tpe, params, result, ctx, instr.pos).flatMap {
          case (idx, ctx1) =>
            resolveLoop(label,
                        BlockType.FunctionType(idx),
                        is,
                        endlabel,
                        ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs),
                        instr.pos,
                        debug)
        }
      case If(label, TypeUse(tpe, params, result), theni, elselabel, elsei, endlabel) =>
        resolveTypeUse(tpe, params, result, ctx, instr.pos).flatMap {
          case (idx, ctx1) =>
            resolveIf(label,
                      BlockType.FunctionType(idx),
                      theni,
                      elselabel,
                      elsei,
                      endlabel,
                      ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs),
                      instr.pos,
                      debug)
        }
      case Br(label)                                   => resolveIndex(label, instr.pos, ctx.labels, "label").map(idx => (r.Br(idx), ctx))
      case BrIf(label)                                 => resolveIndex(label, instr.pos, ctx.labels, "label").map(idx => (r.BrIf(idx), ctx))
      case BrTable(table, lbl)                         => resolveBrTable(table, lbl, ctx, instr.pos)
      case Throw(tag)                                  => resolveIndex(tag, instr.pos, ctx.tags, "tag").map(idx => (r.Throw(idx), ctx))
      case ThrowRef()                                  => F.pure((r.ThrowRef, ctx))
      case TryTable(label, TypeUse(tpe, params, results), catches, body, endlabel) =>
        resolveTypeUse(tpe, params, results, ctx, instr.pos).flatMap {
          case (idx, ctx1) =>
            resolveTryTable(label, BlockType.FunctionType(idx), catches, body, endlabel,
              ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs), instr.pos, debug)
        }
      case Return()                                    => F.pure((r.Return, ctx))
      case Call(lbl)                                   => resolveCall(lbl, ctx, instr.pos)
      case ReturnCall(lbl)                             => resolveIndex(lbl, instr.pos, ctx.funcs, "function").map { idx => (r.ReturnCall(idx), ctx) }
      case ReturnCallIndirect(tab, TypeUse(tpe, params, results)) => resolveReturnCallIndirect(tab, tpe, params, results, ctx, instr.pos)
      case ReturnCallRef(lbl)                          => resolveIndex(lbl, instr.pos, ctx.types, "type").map { idx => (r.ReturnCallRef(idx), ctx) }
      case CallIndirect(tab, TypeUse(tpe, params, results)) => resolveCallIndirect(tab, tpe, params, results, ctx, instr.pos)
      case inst: ShapedVectorInst => resolveVectorInst(inst, ctx)
      case inst: VVectorTernop => resolveVectorTernop(inst, ctx)
      case v128.Load(align, offset) => F.pure((r.v128.Load(align, offset), ctx))
      case inst: v128.LoadShape => resolveVectorLoadShape(inst, ctx)
      case inst: v128.LoadSplat => resolveVectorLoadSplat(inst, ctx)
      case inst: v128.LoadZero  => resolveVectorLoadZero(inst, ctx)
      case inst: v128.LoadLane => resolveVectorLoadLane(inst, ctx)
      case inst: v128.Store => resolveVectorStore(inst, ctx)
      case inst: v128.StoreLane => resolveVectorStoreLane(inst, ctx)
    }

  private def resolveTryTable(label: Id,
                              tpe: BlockType,
                              catches: Vector[CatchClause],
                              body: Seq[Inst],
                              endlabel: Id,
                              ctx: ResolverContext,
                              pos: Int,
                              debug: Boolean): F[(r.Inst, ResolverContext)] =
    checkLabels(label, endlabel, pos).flatMap { _ =>
      // Resolve catch clauses
      catches.toVector.foldLeftM(Vector.empty[r.CatchClause]) {
        case (acc, catchClause) =>
          resolveCatchClause(catchClause, ctx).map(acc :+ _)
      }.flatMap { resolvedCatches =>
        // Resolve body with label pushed
        resolveAll(body, ctx.pushLabel(label, pos, debug), debug).map {
          case (bodyInsts, ctx2) =>
            (r.TryTable(tpe, resolvedCatches, bodyInsts), ctx2.popLabel)
        }
      }
    }

  private def resolveCatchClause(clause: CatchClause, ctx: ResolverContext): F[r.CatchClause] =
    clause match {
      case CatchClause.Catch(tag, lbl) =>
        for {
          tagIdx <- resolveIndex(tag, clause.pos, ctx.tags, "tag")
          lblIdx <- resolveIndex(lbl, clause.pos, ctx.labels, "label")
        } yield r.CatchClause.Catch(tagIdx, lblIdx)

      case CatchClause.CatchRef(tag, lbl) =>
        for {
          tagIdx <- resolveIndex(tag, clause.pos, ctx.tags, "tag")
          lblIdx <- resolveIndex(lbl, clause.pos, ctx.labels, "label")
        } yield r.CatchClause.CatchRef(tagIdx, lblIdx)

      case CatchClause.CatchAll(lbl) =>
        resolveIndex(lbl, clause.pos, ctx.labels, "label").map(r.CatchClause.CatchAll(_))

      case CatchClause.CatchAllRef(lbl) =>
        resolveIndex(lbl, clause.pos, ctx.labels, "label").map(r.CatchClause.CatchAllRef(_))
    }

  private def resolveVectorInst(inst: ShapedVectorInst, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = {
    inst match {
      case unop: VectorUnop => resolveVectorUnop(unop, ctx)
      case binop: VectorBinop => resolveVectorBinop(binop, ctx)
      case testop: VectorTestop => resolveVectorTestop(testop, ctx)
      case relop: VectorRelop => resolveVectorRelop(relop, ctx)
      case minmaxop: IVectorMinMaxop => resolveVectorMinMaxop(minmaxop, ctx)
      case shiftop: IVectorShiftop => resolveVectorShiftop(shiftop, ctx)
      case v128.Const(bytes, _) => F.pure((r.v128.Const(bytes), ctx))
      case v128.Shuffle(idx, _) => F.pure((r.i8x16.Shuffle(idx), ctx))
      case v128.Swizzle(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.Swizzle, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"Swizzle not supported for shape $s"))
        }
      case v128.Splat(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.Splat, ctx))
          case VectorIShape.i16x8 => F.pure((r.i16x8.Splat, ctx))
          case VectorIShape.i32x4 => F.pure((r.i32x4.Splat, ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.Splat, ctx))
          case VectorFShape.f32x4 => F.pure((r.f32x4.Splat, ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.Splat, ctx))
        }
      case v128.ExtractLane(idx, s) =>
        s match {
          case VectorIShape.i32x4 => F.pure((r.i32x4.ExtractLane(idx), ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.ExtractLane(idx), ctx))
          case VectorFShape.f32x4 => F.pure((r.f32x4.ExtractLane(idx), ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.ExtractLane(idx), ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"ExtractLane not supported for shape $s"))
        }
      case v128.ExtractLaneSign(idx, shape, signed) =>
        (shape, signed) match {
          case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.ExtractLaneS(idx), ctx))
          case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.ExtractLaneU(idx), ctx))
          case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.ExtractLaneS(idx), ctx))
          case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.ExtractLaneU(idx), ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"ExtractLaneSign not supported for shape $shape and $signed"))
        }
      case v128.ReplaceLane(idx, s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.ReplaceLane(idx), ctx))
          case VectorIShape.i16x8 => F.pure((r.i16x8.ReplaceLane(idx), ctx))
          case VectorIShape.i32x4 => F.pure((r.i32x4.ReplaceLane(idx), ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.ReplaceLane(idx), ctx))
          case VectorFShape.f32x4 => F.pure((r.f32x4.ReplaceLane(idx), ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.ReplaceLane(idx), ctx))
        }
      case v128.PopCnt(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.Popcnt, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"PopCnt not supported for shape $s"))
        }
      case v128.Q15MulrSatS(s) =>
        s match {
          case VectorIShape.i16x8 => F.pure((r.i16x8.Q15MulrSatS, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"Q15MulrSatS not supported for shape $s"))
        }
      case v128.Dot(shape, targetShape) =>
        (shape, targetShape) match {
          case (VectorIShape.i32x4, VectorIShape.i16x8) => F.pure((r.i32x4.DotI16x8S, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"Dot not supported for shape $shape and target shape $targetShape"))
        }
      case v128.Bitmask(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.Bitmask, ctx))
          case VectorIShape.i16x8 => F.pure((r.i16x8.Bitmask, ctx))
          case VectorIShape.i32x4 => F.pure((r.i32x4.Bitmask, ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.Bitmask, ctx))
        }
      case v128.Narrow(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorIShape.i8x16, VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i8x16.NarrowI16x8S, ctx))
          case (VectorIShape.i8x16, VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i8x16.NarrowI16x8U, ctx))
          case (VectorIShape.i16x8, VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i16x8.NarrowI32x4S, ctx))
          case (VectorIShape.i16x8, VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i16x8.NarrowI32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"Narrow not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.Extend(shape, targetShape, half, signed) =>
        (shape, targetShape, half, signed) match {
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.low, VectorSigned.signed) => F.pure((r.i16x8.ExtendLowI8x16S, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.low, VectorSigned.unsigned) => F.pure((r.i16x8.ExtendLowI8x16U, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.high, VectorSigned.signed) => F.pure((r.i16x8.ExtendHighI8x16S, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.high, VectorSigned.unsigned) => F.pure((r.i16x8.ExtendHighI8x16U, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.low, VectorSigned.signed) => F.pure((r.i32x4.ExtendLowI16x8S, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.low, VectorSigned.unsigned) => F.pure((r.i32x4.ExtendLowI16x8U, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.high, VectorSigned.signed) => F.pure((r.i32x4.ExtendHighI16x8S, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.high, VectorSigned.unsigned) => F.pure((r.i32x4.ExtendHighI16x8U, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.low, VectorSigned.signed) => F.pure((r.i64x2.ExtendLowI32x4S, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.low, VectorSigned.unsigned) => F.pure((r.i64x2.ExtendLowI32x4U, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.high, VectorSigned.signed) => F.pure((r.i64x2.ExtendHighI32x4S, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.high, VectorSigned.unsigned) => F.pure((r.i64x2.ExtendHighI32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"Extend not supported for shape $shape and target shape $targetShape with half $half and signed $signed"))
        }
      case v128.AvgrU(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.AvgrU, ctx))
          case VectorIShape.i16x8 => F.pure((r.i16x8.AvgrU, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"AvgrU not supported for shape $s"))
        }
      case v128.ExtMul(shape, targetShape, half, signed) =>
        (shape, targetShape, half, signed) match {
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.low, VectorSigned.signed) => F.pure((r.i16x8.ExtmulLowI8x16S, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.low, VectorSigned.unsigned) => F.pure((r.i16x8.ExtmulLowI8x16U, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.high, VectorSigned.signed) => F.pure((r.i16x8.ExtmulHighI8x16S, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorHalfType.high, VectorSigned.unsigned) => F.pure((r.i16x8.ExtmulHighI8x16U, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.low, VectorSigned.signed) => F.pure((r.i32x4.ExtmulLowI16x8S, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.low, VectorSigned.unsigned) => F.pure((r.i32x4.ExtmulLowI16x8U, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.high, VectorSigned.signed) => F.pure((r.i32x4.ExtmulHighI16x8S, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorHalfType.high, VectorSigned.unsigned) => F.pure((r.i32x4.ExtmulHighI16x8U, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.low, VectorSigned.signed) => F.pure((r.i64x2.ExtmulLowI32x4S, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.low, VectorSigned.unsigned) => F.pure((r.i64x2.ExtmulLowI32x4U, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.high, VectorSigned.signed) => F.pure((r.i64x2.ExtmulHighI32x4S, ctx))
          case (VectorIShape.i64x2, VectorIShape.i32x4, VectorHalfType.high, VectorSigned.unsigned) => F.pure((r.i64x2.ExtmulHighI32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"ExtMul not supported for shape $shape and target shape $targetShape with half $half and signed $signed"))
        }
      case v128.ExtAddPairwise(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i16x8.ExtaddPairwiseI8x16S, ctx))
          case (VectorIShape.i16x8, VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i16x8.ExtaddPairwiseI8x16U, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i32x4.ExtaddPairwiseI16x8S, ctx))
          case (VectorIShape.i32x4, VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i32x4.ExtaddPairwiseI16x8U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"ExtAddPairwise not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.TruncSat(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorIShape.i32x4, VectorFShape.f32x4, VectorSigned.signed) => F.pure((r.i32x4.TruncSatF32x4S, ctx))
          case (VectorIShape.i32x4, VectorFShape.f32x4, VectorSigned.unsigned) => F.pure((r.i32x4.TruncSatF32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"TruncSat not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.TruncSatZero(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorIShape.i32x4, VectorFShape.f64x2, VectorSigned.signed) => F.pure((r.i32x4.TruncSatF64x2SZero, ctx))
          case (VectorIShape.i32x4, VectorFShape.f64x2, VectorSigned.unsigned) => F.pure((r.i32x4.TruncSatF64x2UZero, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"TruncSatZero not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.Convert(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorFShape.f32x4, VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.f32x4.ConvertI32x4S, ctx))
          case (VectorFShape.f32x4, VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.f32x4.ConvertI32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"Convert not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.ConvertLow(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorFShape.f64x2, VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.f64x2.ConvertLowI32x4S, ctx))
          case (VectorFShape.f64x2, VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.f64x2.ConvertLowI32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"ConvertLow not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.DemoteZero(shape, targetShape) =>
        (shape, targetShape) match {
          case (VectorFShape.f32x4, VectorFShape.f64x2) => F.pure((r.f32x4.DemoteF64x2Zero, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"DemoteZero not supported for shape $shape and target shape $targetShape"))
        }
      case v128.PromoteLow(shape, targetShape) =>
        (shape, targetShape) match {
          case (VectorFShape.f64x2, VectorFShape.f32x4) => F.pure((r.f64x2.PromoteLowF32x4, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"PromoteLow not supported for shape $shape and target shape $targetShape"))
        }
      case v128.IMul(s) =>
        s match {
          case VectorIShape.i16x8 => F.pure((r.i16x8.Mul, ctx))
          case VectorIShape.i32x4 => F.pure((r.i32x4.Mul, ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.Mul, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"IMul not supported for shape $s"))
        }
      // Relaxed SIMD
      case v128.RelaxedSwizzle() => F.pure((r.i8x16.RelaxedSwizzle, ctx))
      case v128.RelaxedTrunc(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorIShape.i32x4, VectorFShape.f32x4, VectorSigned.signed) => F.pure((r.i32x4.RelaxedTruncF32x4S, ctx))
          case (VectorIShape.i32x4, VectorFShape.f32x4, VectorSigned.unsigned) => F.pure((r.i32x4.RelaxedTruncF32x4U, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"RelaxedTrunc not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.RelaxedTruncZero(shape, targetShape, signed) =>
        (shape, targetShape, signed) match {
          case (VectorIShape.i32x4, VectorFShape.f64x2, VectorSigned.signed) => F.pure((r.i32x4.RelaxedTruncF64x2SZero, ctx))
          case (VectorIShape.i32x4, VectorFShape.f64x2, VectorSigned.unsigned) => F.pure((r.i32x4.RelaxedTruncF64x2UZero, ctx))
          case _ => F.raiseError(new IllegalArgumentException(s"RelaxedTruncZero not supported for shape $shape and target shape $targetShape with signed $signed"))
        }
      case v128.RelaxedMadd(s) =>
        s match {
          case VectorFShape.f32x4 => F.pure((r.f32x4.RelaxedMadd, ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.RelaxedMadd, ctx))
        }
      case v128.RelaxedNmadd(s) =>
        s match {
          case VectorFShape.f32x4 => F.pure((r.f32x4.RelaxedNmadd, ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.RelaxedNmadd, ctx))
        }
      case v128.RelaxedLaneselect(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.RelaxedLaneselect, ctx))
          case VectorIShape.i16x8 => F.pure((r.i16x8.RelaxedLaneselect, ctx))
          case VectorIShape.i32x4 => F.pure((r.i32x4.RelaxedLaneselect, ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.RelaxedLaneselect, ctx))
        }
      case v128.RelaxedMin(s) =>
        s match {
          case VectorFShape.f32x4 => F.pure((r.f32x4.RelaxedMin, ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.RelaxedMin, ctx))
        }
      case v128.RelaxedMax(s) =>
        s match {
          case VectorFShape.f32x4 => F.pure((r.f32x4.RelaxedMax, ctx))
          case VectorFShape.f64x2 => F.pure((r.f64x2.RelaxedMax, ctx))
        }
      case v128.RelaxedQ15MulrS() => F.pure((r.i16x8.RelaxedQ15MulrS, ctx))
      case v128.RelaxedDotI8x16I7x16S() => F.pure((r.i16x8.RelaxedDotI8x16I7x16S, ctx))
      case v128.RelaxedDotI8x16I7x16AddS() => F.pure((r.i32x4.RelaxedDotI8x16I7x16AddS, ctx))
    }
  }

  private def resolveVectorTernop(inst: VVectorTernop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case v128.BitSelect() => F.pure((r.v128.BitSelect, ctx))
    }

  private def resolveVectorTestop(inst: VectorTestop, context: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case testop: VVectorTestop =>
        testop match {
          case v128.AnyTrue() => F.pure((r.v128.AnyTrue, context))
        }
      case testop: IVectorTestop =>
        testop match {
          case v128.AllTrue(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.AllTrue, context))
              case VectorIShape.i16x8 => F.pure((r.i16x8.AllTrue, context))
              case VectorIShape.i32x4 => F.pure((r.i32x4.AllTrue, context))
              case VectorIShape.i64x2 => F.pure((r.i64x2.AllTrue, context))
            }
        }
    }

  private def resolveVectorRelop(inst: VectorRelop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case relop: IVectorRelop =>
        relop match {
          case v128.IEq(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.Eq, ctx))
              case VectorIShape.i16x8 => F.pure((r.i16x8.Eq, ctx))
              case VectorIShape.i32x4 => F.pure((r.i32x4.Eq, ctx))
              case VectorIShape.i64x2 => F.pure((r.i64x2.Eq, ctx))
            }
          case v128.INe(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.Ne, ctx))
              case VectorIShape.i16x8 => F.pure((r.i16x8.Ne, ctx))
              case VectorIShape.i32x4 => F.pure((r.i32x4.Ne, ctx))
              case VectorIShape.i64x2 => F.pure((r.i64x2.Ne, ctx))
            }
          case v128.ILt(s, sign) =>
            (s, sign) match {
              case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.LtS, ctx))
              case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.LtU, ctx))
              case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.LtS, ctx))
              case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.LtU, ctx))
              case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.LtS, ctx))
              case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.LtU, ctx))
              case (VectorIShape.i64x2, _) => F.pure((r.i64x2.LtS, ctx))
            }
          case v128.IGt(s, sign) =>
            (s, sign) match {
              case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.GtS, ctx))
              case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.GtU, ctx))
              case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.GtS, ctx))
              case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.GtU, ctx))
              case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.GtS, ctx))
              case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.GtU, ctx))
              case (VectorIShape.i64x2, _) => F.pure((r.i64x2.GtS, ctx))
            }
          case v128.ILe(s, sign) =>
            (s, sign) match {
              case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.LeS, ctx))
              case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.LeU, ctx))
              case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.LeS, ctx))
              case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.LeU, ctx))
              case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.LeS, ctx))
              case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.LeU, ctx))
              case (VectorIShape.i64x2, _) => F.pure((r.i64x2.LeS, ctx))
            }
          case v128.IGe(s, sign) =>
            (s, sign) match {
              case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.GeS, ctx))
              case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.GeU, ctx))
              case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.GeS, ctx))
              case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.GeU, ctx))
              case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.GeS, ctx))
              case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.GeU, ctx))
              case (VectorIShape.i64x2, _) => F.pure((r.i64x2.GeS, ctx))
            }
        }
      case relop: FVectorRelop =>
        relop match {
          case v128.FEq(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Eq, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Eq, ctx))
            }
          case v128.FNe(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Ne, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Ne, ctx))
            }
          case v128.FLt(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Lt, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Lt, ctx))
            }
          case v128.FGt(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Gt, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Gt, ctx))
            }
          case v128.FLe(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Le, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Le, ctx))
            }
          case v128.FGe(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Ge, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Ge, ctx))
            }
        }
    }

  private def resolveVectorUnop(inst: VectorUnop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case unop: IVectorUnop =>
        unop match {
          case v128.IAbs(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.Abs, ctx))
              case VectorIShape.i16x8 => F.pure((r.i16x8.Abs, ctx))
              case VectorIShape.i32x4 => F.pure((r.i32x4.Abs, ctx))
              case VectorIShape.i64x2 => F.pure((r.i64x2.Abs, ctx))
            }
          case v128.INeg(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.Neg, ctx))
              case VectorIShape.i16x8 => F.pure((r.i16x8.Neg, ctx))
              case VectorIShape.i32x4 => F.pure((r.i32x4.Neg, ctx))
              case VectorIShape.i64x2 => F.pure((r.i64x2.Neg, ctx))
            }
        }
      case unop: FVectorUnop =>
        unop match {
          case v128.FAbs(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Abs, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Abs, ctx))
            }
          case v128.FNeg(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Neg, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Neg, ctx))
            }
          case v128.FSqrt(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Sqrt, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Sqrt, ctx))
            }
          case v128.FCeil(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Ceil, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Ceil, ctx))
            }
          case v128.FFloor(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Floor, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Floor, ctx))
            }
          case v128.FTrunc(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Trunc, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Trunc, ctx))
            }
          case v128.FNearest(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Nearest, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Nearest, ctx))
            }
        }
      case unop: VVectorUnop =>
        unop match {
          case v128.Not() => F.pure((r.v128.Not, ctx))
        }
    }

  private def resolveVectorBinop(inst: VectorBinop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case binop: IVectorBinop =>
        binop match {
          case v128.IAdd(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.Add, ctx))
              case VectorIShape.i16x8 => F.pure((r.i16x8.Add, ctx))
              case VectorIShape.i32x4 => F.pure((r.i32x4.Add, ctx))
              case VectorIShape.i64x2 => F.pure((r.i64x2.Add, ctx))
            }
          case v128.ISub(s) =>
            s match {
              case VectorIShape.i8x16 => F.pure((r.i8x16.Sub, ctx))
              case VectorIShape.i16x8 => F.pure((r.i16x8.Sub, ctx))
              case VectorIShape.i32x4 => F.pure((r.i32x4.Sub, ctx))
              case VectorIShape.i64x2 => F.pure((r.i64x2.Sub, ctx))
            }
        }
      case binop: FVectorBinop =>
        binop match {
          case v128.FAdd(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Add, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Add, ctx))
            }
          case v128.FSub(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Sub, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Sub, ctx))
            }
          case v128.FMul(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Mul, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Mul, ctx))
            }
          case v128.FDiv(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Div, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Div, ctx))
            }
          case v128.FMin(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Min, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Min, ctx))
            }
          case v128.FMax(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.Max, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.Max, ctx))
            }
          case v128.PMin(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.PMin, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.PMin, ctx))
            }
          case v128.PMax(s) =>
            s match {
              case VectorFShape.f32x4 => F.pure((r.f32x4.PMax, ctx))
              case VectorFShape.f64x2 => F.pure((r.f64x2.PMax, ctx))
            }
        }
      case binop: VVectorBinop =>
        binop match {
          case v128.And() => F.pure((r.v128.And, ctx))
          case v128.AndNot() => F.pure((r.v128.AndNot, ctx))
          case v128.Or() => F.pure((r.v128.Or, ctx))
          case v128.Xor() => F.pure((r.v128.Xor, ctx))
        }

      case satBinop: IVectorSatBinop => resolveVectorSatBinop(satBinop, ctx)
    }

  private def resolveVectorSatBinop(inst: IVectorSatBinop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case v128.IAddSat(s, signed) =>
        (s, signed) match {
          case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.AddSatS, ctx))
          case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.AddSatU, ctx))
          case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.AddSatS, ctx))
          case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.AddSatU, ctx))
        }
      case v128.ISubSat(s, signed) =>
        (s, signed) match {
          case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.SubSatS, ctx))
          case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.SubSatU, ctx))
          case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.SubSatS, ctx))
          case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.SubSatU, ctx))
        }
    }

  private def resolveVectorMinMaxop(inst: IVectorMinMaxop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case v128.IMin(s, signed) =>
        (s, signed) match {
          case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.MinS, ctx))
          case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.MinU, ctx))
          case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.MinS, ctx))
          case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.MinU, ctx))
          case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.MinS, ctx))
          case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.MinU, ctx))
        }
      case v128.IMax(s, signed) =>
        (s, signed) match {
          case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.MaxS, ctx))
          case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.MaxU, ctx))
          case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.MaxS, ctx))
          case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.MaxU, ctx))
          case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.MaxS, ctx))
          case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.MaxU, ctx))
        }
    }

  private def resolveVectorShiftop(inst: IVectorShiftop, ctx: ResolverContext): F[(r.Inst, ResolverContext)] =
    inst match {
      case v128.IShl(s) =>
        s match {
          case VectorIShape.i8x16 => F.pure((r.i8x16.Shl, ctx))
          case VectorIShape.i16x8 => F.pure((r.i16x8.Shl, ctx))
          case VectorIShape.i32x4 => F.pure((r.i32x4.Shl, ctx))
          case VectorIShape.i64x2 => F.pure((r.i64x2.Shl, ctx))
        }
      case v128.IShr(s, signed) =>
        (s, signed) match {
          case (VectorIShape.i8x16, VectorSigned.signed) => F.pure((r.i8x16.ShrS, ctx))
          case (VectorIShape.i8x16, VectorSigned.unsigned) => F.pure((r.i8x16.ShrU, ctx))
          case (VectorIShape.i16x8, VectorSigned.signed) => F.pure((r.i16x8.ShrS, ctx))
          case (VectorIShape.i16x8, VectorSigned.unsigned) => F.pure((r.i16x8.ShrU, ctx))
          case (VectorIShape.i32x4, VectorSigned.signed) => F.pure((r.i32x4.ShrS, ctx))
          case (VectorIShape.i32x4, VectorSigned.unsigned) => F.pure((r.i32x4.ShrU, ctx))
          case (VectorIShape.i64x2, VectorSigned.signed) => F.pure((r.i64x2.ShrS, ctx))
          case (VectorIShape.i64x2, VectorSigned.unsigned) => F.pure((r.i64x2.ShrU, ctx))
        }
    }

  private def resolveVectorLoadShape(inst: v128.LoadShape, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = {
    inst.shape match {
      case VectorMemoryShape.i8x8_s => F.pure((r.v128.Load8x8S(inst.align, inst.offset), ctx))
      case VectorMemoryShape.i8x8_u => F.pure((r.v128.Load8x8U(inst.align, inst.offset), ctx))
      case VectorMemoryShape.i16x4_s => F.pure((r.v128.Load16x4S(inst.align, inst.offset), ctx))
      case VectorMemoryShape.i16x4_u => F.pure((r.v128.Load16x4U(inst.align, inst.offset), ctx))
      case VectorMemoryShape.i32x2_s => F.pure((r.v128.Load32x2S(inst.align, inst.offset), ctx))
      case VectorMemoryShape.i32x2_u => F.pure((r.v128.Load32x2U(inst.align, inst.offset), ctx))
    }
  }

  private def resolveVectorLoadSplat(splat: v128.LoadSplat, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = {
    splat.shape match {
      case VectorSplatShape.i8_splat => F.pure((r.v128.Load8Splat(splat.align, splat.offset), ctx))
      case VectorSplatShape.i16_splat => F.pure((r.v128.Load16Splat(splat.align, splat.offset), ctx))
      case VectorSplatShape.i32_splat => F.pure((r.v128.Load32Splat(splat.align, splat.offset), ctx))
      case VectorSplatShape.i64_splat => F.pure((r.v128.Load64Splat(splat.align, splat.offset), ctx))
    }
  }

  private def resolveVectorLoadZero(zero: v128.LoadZero, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = {
    zero.shape match {
      case VectorZeroShape.i32_zero => F.pure((r.v128.Load32Zero(zero.align, zero.offset), ctx))
      case VectorZeroShape.i64_zero => F.pure((r.v128.Load64Zero(zero.align, zero.offset), ctx))
    }
  }

  private def resolveVectorLoadLane(inst: v128.LoadLane, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = {
    inst.laneWidth match {
      case 8 => F.pure((r.v128.Load8Lane(inst.align, inst.offset, inst.laneIdx), ctx))
      case 16 => F.pure((r.v128.Load16Lane(inst.align, inst.offset, inst.laneIdx), ctx))
      case 32 => F.pure((r.v128.Load32Lane(inst.align, inst.offset, inst.laneIdx), ctx))
      case 64 => F.pure((r.v128.Load64Lane(inst.align, inst.offset, inst.laneIdx), ctx))
    }
  }

  private def resolveVectorStore(inst: v128.Store, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = F.pure((r.v128.Store(inst.align, inst.offset), ctx))

  private def resolveVectorStoreLane(inst: v128.StoreLane, ctx: ResolverContext): F[(r.Inst, ResolverContext)] = {
    inst.laneWidth match {
      case 8 => F.pure((r.v128.Store8Lane(inst.align, inst.offset, inst.laneIdx), ctx))
      case 16 => F.pure((r.v128.Store16Lane(inst.align, inst.offset, inst.laneIdx), ctx))
      case 32 => F.pure((r.v128.Store32Lane(inst.align, inst.offset, inst.laneIdx), ctx))
      case 64 => F.pure((r.v128.Store64Lane(inst.align, inst.offset, inst.laneIdx), ctx))
    }
  }

  private def resolveIndices(idx: Seq[Index], pos: Int, vars: Vector[Def], kind: String)(
      implicit F: MonadError[F, Throwable]): F[Vector[Int]] =
    F.tailRecM((idx, new VectorBuilder[Int])) {
      case (Seq(), acc) => F.pure(Right(acc.result()))
      case (Seq(idx, rest @ _*), acc) =>
        resolveIndex(idx, pos, vars, kind).map(idx => Left((rest, acc += idx)))
    }

  private def resolveIndex(idx: Index, pos: Int, vars: Vector[Def], kind: String)(
      implicit F: MonadError[F, Throwable]): F[Int] =
    idx match {
      case Left(idx) =>
        F.pure(idx)
      case Right(id) =>
        val idx = vars.indexWhere(_.id == id)
        if (idx >= 0)
          F.pure(idx)
        else {
          print(idx)
          F.raiseError(new ResolutionException(f"Unknown $kind with name $id", Seq(pos)))
        }
    }

  private def resolveBlock(label: Id,
                           tpe: BlockType,
                           is: Seq[Inst],
                           endlabel: Id,
                           ctx: ResolverContext,
                           pos: Int,
                           debug: Boolean)(implicit F: MonadError[F, Throwable]): F[(r.Inst, ResolverContext)] =
    checkLabels(label, endlabel, pos).flatMap { _ =>
      resolveAll(is, ctx.pushLabel(label, pos, debug), debug).map {
        case (is, ctx) =>
          (r.Block(tpe, is), ctx.popLabel)
      }
    }

  private def resolveLoop(label: Id,
                          tpe: BlockType,
                          is: Seq[Inst],
                          endlabel: Id,
                          ctx: ResolverContext,
                          pos: Int,
                          debug: Boolean)(implicit F: MonadError[F, Throwable]): F[(r.Inst, ResolverContext)] =
    checkLabels(label, endlabel, pos).flatMap { _ =>
      resolveAll(is, ctx.pushLabel(label, pos, debug), debug).map {
        case (is, ctx) => (r.Loop(tpe, is), ctx.popLabel)
      }
    }

  private def resolveIf(label: Id,
                        tpe: BlockType,
                        theni: Seq[Inst],
                        elselabel: Id,
                        elsei: Seq[Inst],
                        endlabel: Id,
                        ctx: ResolverContext,
                        pos: Int,
                        debug: Boolean): F[(r.Inst, ResolverContext)] =
    checkLabels(label, elselabel, pos).flatMap { _ =>
      checkLabels(label, endlabel, pos).flatMap { _ =>
        resolveAll(theni, ctx.pushLabel(label, pos, debug), debug).flatMap {
          case (theni, ctx) =>
            resolveAll(elsei, ctx, debug).map {
              case (elsei, ctx) =>
                (r.If(tpe, theni, elsei), ctx.popLabel)
            }
        }
      }
    }

  private def resolveBrTable(table: Vector[Index], lbl: Index, ctx: ResolverContext, pos: Int)(
      implicit F: MonadError[F, Throwable]): F[(r.Inst, ResolverContext)] =
    resolveIndices(table, pos, ctx.labels, "labels").flatMap { table =>
      resolveIndex(lbl, pos, ctx.labels, "labels").map { lbl => (r.BrTable(table, lbl), ctx) }
    }

  private def resolveCall(lbl: Index, ctx: ResolverContext, pos: Int)(
      implicit F: MonadError[F, Throwable]): F[(r.Inst, ResolverContext)] =
    resolveIndex(lbl, pos, ctx.funcs, "function").map { idx => (r.Call(idx), ctx) }

  private def resolveCallIndirect(tableIdx: Index,
                                  tpe: Option[Index],
                                  params: Vector[Param],
                                  results: Vector[ValType],
                                  ctx: ResolverContext,
                                  pos: Int): F[(r.Inst, ResolverContext)] = {
    resolveTypeUse(tpe, params, results, ctx, pos).flatMap {
      case (idx, ctx1) =>
        if (ctx1.locals.forall(_.id == NoId)) {
          tableIdx match {
            case Left(i) => F.pure((r.CallIndirect(i,idx), ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs)))
            case Right(id) => F.pure((r.CallIndirect(ctx.tables.indexWhere(_.id == id),idx), ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs)))
          }
        } else
          F.raiseError(
            new ResolutionException(f"Parameters are not allowed to be named in call indirect: ${ctx1.locals}",
                                    Seq(pos)))
    }
  }

  private def resolveReturnCallIndirect(tableIdx: Index,
                                        tpe: Option[Index],
                                        params: Vector[Param],
                                        results: Vector[ValType],
                                        ctx: ResolverContext,
                                        pos: Int): F[(r.Inst, ResolverContext)] = {
    resolveTypeUse(tpe, params, results, ctx, pos).flatMap {
      case (idx, ctx1) =>
        if (ctx1.locals.forall(_.id == NoId)) {
          tableIdx match {
            case Left(i) => F.pure((r.ReturnCallIndirect(i,idx), ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs)))
            case Right(id) => F.pure((r.ReturnCallIndirect(ctx.tables.indexWhere(_.id == id),idx), ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs)))
          }
        } else
          F.raiseError(
            new ResolutionException(f"Parameters are not allowed to be named in return_call_indirect: ${ctx1.locals}",
                                    Seq(pos)))
    }
  }

  private def resolveTypeUse(tpe: Option[Index],
                             params: Vector[Param],
                             results: Vector[ValType],
                             ctx: ResolverContext,
                             pos: Int): F[(Int, ResolverContext)] = {
    val (nparams, tparams) = params.unzip
    if (distinctNames(nparams)) {
      tpe match {
        case Some(tpe) =>
          resolveIndex(tpe, pos, ctx.types, "type").flatMap { idx =>
            if (idx >= 0 && idx < ctx.typedefs.size)
              if (params.isEmpty && results.isEmpty)
                F.pure((idx, ResolverContext(locals = Vector.fill(ctx.typedefs(idx).params.size)(Def(NoId, pos)))))
              else
                ctx.typedefs(idx) match {
                  case FuncType(`tparams`, `results`) =>
                    F.pure((idx, ResolverContext(locals = nparams.map(Def(_, pos)))))
                  case _ =>
                    F.raiseError(new ResolutionException(f"Incompatible types", Seq(pos)))
                }
            else
              F.raiseError(new ResolutionException(f"Unknown type $idx", Seq(pos)))
          }
        case None =>
          val functype = FuncType(tparams, results)
          val idx = ctx.typedefs.indexOf(functype)
          if (idx >= 0)
            F.pure((idx, ResolverContext(locals = nparams.map(Def(_, pos)))))
          else
            F.pure((ctx.typedefs.size, ResolverContext(locals = nparams.map(Def(_, pos)), typedefs = Vector(functype))))
      }
    } else {
      F.raiseError(new ResolutionException(f"Duplicate parameter names", Seq(pos)))
    }
  }

  private def checkLabels(start: Id, end: Id, pos: Int): F[Unit] =
    (start, end) match {
      case (SomeId(s), SomeId(e)) if s != e =>
        F.raiseError(new ResolutionException(f"Start and end labels must match", Seq(pos)))
      case _ => F.pure(())
    }

  private def distinctNames(names: Vector[Id]): Boolean = {
    @tailrec
    def loop(idx: Int, seen: Set[Id]): Boolean =
      if (idx >= names.size)
        true
      else
        names(idx) match {
          case NoId =>
            loop(idx + 1, seen)
          case id =>
            if (seen.contains(id))
              false
            else
              loop(idx + 1, seen + id)
        }
    loop(0, Set.empty)
  }

  /** Resolves the entire module, stopping on the first encountered error. */
  def resolve(mod: Module, debug: Boolean = false): F[Stream[F, r.Section]] = {
    // first we initialize the resolver context with declared identifiers
    // a variation from the spec is that fresh identifiers are not syntactically correct
    // (they do not start with a "$"). This ensures that they indeed are fresh
    val ctx = mod.fields.foldLeft(ResolverContext(name = mod.id)) {
      case (ctx, fld @ Type(id, _, tpe)) =>
        ctx.copy(types = ctx.types :+ Def(id, fld.pos), typedefs = ctx.typedefs :+ tpe)
      case (ctx, fld @ Function(id, _, _, _)) =>
        ctx.copy(funcs = ctx.funcs :+ Def(id, fld.pos))
      case (ctx, fld @ Table(id, _)) =>
        ctx.copy(tables = ctx.tables :+ Def(id, fld.pos))
      case (ctx, fld @ Elem(id, _, _, _)) =>
        ctx.copy(elems = ctx.elems :+ Def(id, fld.pos))
      case (ctx, fld @ Data(id, _, _)) =>
        ctx.copy(data = ctx.data :+ Def(id, fld.pos))
      case (ctx, fld @ Memory(id, _)) =>
        ctx.copy(mems = ctx.mems :+ Def(id, fld.pos))
      case (ctx, fld @ Global(id, _, _)) =>
        ctx.copy(globals = ctx.globals :+ Def(id, fld.pos))
      case (ctx, fld @ Import(_, _, ImportDesc.Tag(id, _))) =>
        ctx.copy(tags = ctx.tags :+ Def(id, fld.pos))
      case (ctx, fld @ Tag(id, _)) =>
        ctx.copy(tags = ctx.tags :+ Def(id, fld.pos))
      case (ctx, fld @ Import(_, _, ImportDesc.Func(id, _))) =>
        ctx.copy(funcs = ctx.funcs :+ Def(id, fld.pos))
      case (ctx, fld @ Import(_, _, ImportDesc.Table(id, _))) =>
        ctx.copy(tables = ctx.tables :+ Def(id, fld.pos))
      case (ctx, fld @ Import(_, _, ImportDesc.Memory(id, _))) =>
        ctx.copy(mems = ctx.mems :+ Def(id, fld.pos))
      case (ctx, fld @ Import(_, _, ImportDesc.Global(id, _))) =>
        ctx.copy(globals = ctx.globals :+ Def(id, fld.pos))
      case (ctx, _) => ctx
    }

    checkWellFormed(ctx).flatMap { _ =>
      F.tailRecM((ctx, mod.fields, r.Module.empty)) {
        case (ctx, Seq(), resolved) =>
          // add potential new functypes
          val resolved1 =
            if (ctx.types.size < ctx.typedefs.size)
              resolved.copy(types = resolved.types ++ ctx.typedefs.drop(ctx.types.size))
            else
              resolved
          F.pure(
            Right(Stream(
              r.Section.Types(resolved1.types),
              r.Section.Imports(resolved1.imports),
              r.Section.Functions(resolved1.funcs.map(_.tpe)),
              r.Section.Tables(resolved1.tables),
              r.Section.Memories(resolved1.mems),
              r.Section.Tags(resolved1.tags), // must come before Exports and Code
              r.Section.Globals(resolved1.globals),
              r.Section.Exports(resolved1.exports)
            ) ++
              Stream.emits(resolved1.start.toSeq.map(r.Section.Start(_))) ++
              Stream(r.Section.Elements(resolved1.elem)) ++
              Stream(r.Section.Datas(resolved1.data))
              ++ Stream(r.Section.DataCount(resolved1.data.size))
              ++ Stream(
                r.Section.Code(resolved1.funcs.map {
                  case r.Func(_, _, locals, body) =>
                    r.FuncBody(locals.map(r.LocalEntry(1, _)), body)
                })
              )
              ++ (if (debug) Stream.eval(makeNames(ctx)) else Stream.empty)))
        case (ctx, Seq(fld, fields @ _*), resolved) =>
          fld match {
            case Import(n1, n2, desc) =>
              if (ctx.importAllowed)
                desc match {
                  case ImportDesc.Func(_, TypeUse(tpe, params, results)) =>
                    for {
                      (idx, ctx1) <- resolveTypeUse(tpe, params, results, ctx, fld.pos)
                    } yield Left(
                      (ctx
                         .copy(typedefs = ctx.typedefs ++ ctx1.typedefs)
                         .withLabelNames(debug)
                         .withLocalNames(Vector(), debug),
                       fields,
                       resolved.copy(imports = resolved.imports :+ r.Import
                         .Function(n1, n2, idx))))
                  case ImportDesc.Tag(_, TypeUse(tpe, params, results)) =>
                    for {
                      (idx, ctx1) <- resolveTypeUse(tpe, params, results, ctx, fld.pos)
                    } yield Left(
                      (ctx
                         .copy(typedefs = ctx.typedefs ++ ctx1.typedefs)
                         .withLabelNames(debug)
                         .withLocalNames(Vector(), debug),
                       fields,
                       resolved.copy(imports = resolved.imports :+ r.Import
                         .Tag(n1, n2, idx))))
                  case ImportDesc.Table(_, tt) =>
                    F.pure(
                      Left(
                        (ctx,
                         fields,
                         resolved.copy(imports = resolved.imports :+ r.Import
                           .Table(n1, n2, tt)))))
                  case ImportDesc.Memory(_, mt) =>
                    F.pure(
                      Left(
                        (ctx,
                         fields,
                         resolved.copy(imports = resolved.imports :+ r.Import
                           .Memory(n1, n2, mt)))))
                  case ImportDesc.Global(_, gt) =>
                    F.pure(
                      Left(
                        (ctx,
                         fields,
                         resolved.copy(imports = resolved.imports :+ r.Import
                           .Global(n1, n2, gt)))))
                }
              else
                F.raiseError(new ResolutionException("imports are not allowed after definitions", Seq(fld.pos)))
            case Type(_, _, ft) =>
              F.pure(Left((ctx, fields, resolved.copy(types = resolved.types :+ ft))))
            case Function(id, TypeUse(tpe, params, results), locals, insts) =>
              for {
                (typeIdx, ctx1) <- resolveTypeUse(tpe, params, results, ctx, fld.pos)
                idx <- resolveIndex(Right(id), fld.pos, ctx.funcs, "function")
                ctx2 = ctx
                  .copy(
                    typedefs = ctx.typedefs ++ ctx1.typedefs,
                    locals = ctx1.locals ++ locals.map(l => Def(l.id, l.pos)).toVector,
                    inFunction = true
                  )
                  .withLabelNames(debug)
                isctx <- resolveAll(insts, ctx2, debug)
                (insts, ctx3) = isctx
              } yield Left(
                (ctx3.copy(locals = Vector.empty).noImport.withLocalNames(ctx2.locals, debug),
                 fields,
                 resolved.copy(funcs = resolved.funcs :+ r.Func(idx, typeIdx, locals.map(_.tpe).toVector, insts))))
            case Table(_, tt) =>
              F.pure(Left((ctx.noImport, fields, resolved.copy(tables = resolved.tables :+ tt))))
            case Memory(_, mt) =>
              F.pure(Left((ctx.noImport, fields, resolved.copy(mems = resolved.mems :+ mt))))
            case Global(_, gt, init) =>
              for {
                isctx <- resolveAll(init, ctx.copy(inFunction = false), debug)
                (init, ctx) = isctx
              } yield Left((ctx.noImport, fields, resolved.copy(globals = resolved.globals :+ r.Global(gt, init))))
            case Export(n, desc) =>
              desc match {
                case ExportDesc.Func(idx) =>
                  for (idx <- resolveIndex(idx, fld.pos, ctx.funcs, "function"))
                    yield Left(
                      (ctx,
                       fields,
                       resolved.copy(exports = resolved.exports :+ r
                         .Export(n, r.ExternalKind.Function, idx))))
                case ExportDesc.Tag(idx) =>
                  for (idx <- resolveIndex(idx, fld.pos, ctx.tags, "tag"))
                    yield Left(
                      (ctx,
                        fields,
                        resolved.copy(exports = resolved.exports :+ r
                          .Export(n, r.ExternalKind.Tag, idx))))
                case ExportDesc.Table(idx) =>
                  for (idx <- resolveIndex(idx, fld.pos, ctx.tables, "table"))
                    yield Left(
                      (ctx,
                       fields,
                       resolved.copy(exports = resolved.exports :+ r
                         .Export(n, r.ExternalKind.Table, idx))))
                case ExportDesc.Memory(idx) =>
                  for (idx <- resolveIndex(idx, fld.pos, ctx.mems, "mem"))
                    yield Left(
                      (ctx,
                       fields,
                       resolved.copy(exports = resolved.exports :+ r
                         .Export(n, r.ExternalKind.Memory, idx))))
                case ExportDesc.Global(idx) =>
                  for (idx <- resolveIndex(idx, fld.pos, ctx.globals, "global"))
                    yield Left(
                      (ctx,
                       fields,
                       resolved.copy(exports = resolved.exports :+ r
                         .Export(n, r.ExternalKind.Global, idx))))
              }
            case StartFunc(idx) =>
              resolved.start match {
                case Some(_) =>
                  F.raiseError(new ResolutionException("start function already defined", Seq(fld.pos)))
                case None =>
                  for (idx <- resolveIndex(idx, fld.pos, ctx.funcs, "function"))
                    yield Left((ctx, fields, resolved.copy(start = Some(idx))))
              }

            case Elem(_, reftype, in, mode) =>
              mode match {
                case swam.text.unresolved.ElemMode.Active(tableIdx, offset) =>
                    for {
                      tidx <- resolveIndex(tableIdx, fld.pos, ctx.tables, "table")
                      (init, ctx) <- in.toVector.foldLeftM((Seq.empty[Vector[r.Inst]], ctx)) {
                        case ((acc, c), insts) =>
                          resolveAll(insts, c, debug).map {
                            case (resolvedInsts, c2) =>
                              (acc :+ resolvedInsts, c2)
                          }
                      }
                      isctx <- resolveAll(offset, ctx.copy(inFunction = false), debug)
                      (offset, ctx) = isctx
                    } yield Left((ctx, fields, resolved.copy(elem = resolved.elem :+ r.Elem(reftype, init, ElemMode.Active(tidx, offset)))))


                case swam.text.unresolved.ElemMode.Passive() =>
                  for {
                    (init, ctx1) <- in.toVector.foldLeftM((Seq.empty[Vector[r.Inst]], ctx)) {
                      case ((acc, c), insts) =>
                        resolveAll(insts, c, debug).map { case (resolvedInsts, c2) =>
                          (acc :+ resolvedInsts, c2)
                        }
                    }
                  } yield Left((ctx1, fields, resolved.copy(elem = resolved.elem :+ r.Elem(reftype, init, ElemMode.Passive()))))

                case swam.text.unresolved.ElemMode.Declarative() =>
                  for {
                    (init, ctx1) <- in.toVector.foldLeftM((Seq.empty[Vector[r.Inst]], ctx)) {
                      case ((acc, c), insts) =>
                        resolveAll(insts, c, debug).map { case (resolvedInsts, c2) =>
                          (acc :+ resolvedInsts, c2)
                        }
                    }
                  } yield Left((ctx1, fields, resolved.copy(elem = resolved.elem :+ r.Elem(reftype, init, ElemMode.Declarative()))))


              }

            case Data(_, data, mode) =>
              mode match {
                case swam.text.unresolved.DataMode.Active(memoryIdx, offset) =>
                  for {
                    midx <- resolveIndex(memoryIdx, fld.pos, ctx.mems, "memory")
                    isctx <- resolveAll(offset, ctx.copy(inFunction = false), debug)
                    (offset, ctx) = isctx
                  } yield Left(
                    (ctx,
                     fields,
                     resolved.copy(data = resolved.data :+ r.Data.apply(BitVector(data), Active(midx, offset)))))
                case swam.text.unresolved.DataMode.Passive() =>
                  F.pure(Left((ctx, fields, resolved.copy(data = resolved.data :+ r.Data(BitVector(data), Passive)))))
              }
              // TODO: Jonas
            case Tag(id, TypeUse(tpe, params, results)) =>
              for {
                (typeIdx, ctx1) <- resolveTypeUse(tpe, params, results, ctx, fld.pos)
              } yield Left(
                (ctx.copy(typedefs = ctx.typedefs ++ ctx1.typedefs).noImport,
                 fields,
                 resolved.copy(tags = resolved.tags :+ typeIdx)))
          }
      }
    }
  }

  private def checkWellFormed(ctx: ResolverContext): F[Unit] =
    for {
      _ <- checkDuplicates(ctx.types, "type")
      _ <- checkDuplicates(ctx.funcs, "function")
      _ <- checkDuplicates(ctx.tables, "table")
      _ <- checkDuplicates(ctx.mems, "memory")
      _ <- checkDuplicates(ctx.globals, "global")
      _ <- checkDuplicates(ctx.locals, "local")
      _ <- checkDuplicates(ctx.labels, "label")
    } yield ()

  private def checkDuplicates(vars: Seq[Def], name: String): F[Unit] =
    F.tailRecM((vars, Map.empty[Id, Int])) {
      case (Seq(), _)                          => F.pure(Right(()))
      case (Seq(Def(NoId, _), rest @ _*), acc) => F.pure(Left((rest, acc)))
      case (Seq(Def(id, pos), rest @ _*), acc) =>
        acc.get(id) match {
          case Some(p) =>
            F.raiseError(new ResolutionException(s"$name identifier $id defined twice", Seq(pos, p)))
          case None =>
            F.pure(Left((rest, acc.updated(id, pos))))
        }
    }

  private def makeNames(ctx: ResolverContext): F[r.Section.Custom] = {
    val moduleName = ctx.name match {
      case SomeId(n) => Some(ModuleName(n))
      case _         => None
    }
    val funcNames = Some(FunctionNames(ctx.funcs.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val typeNames = Some(TypeNames(ctx.types.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val tableNames = Some(TableNames(ctx.tables.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val elemNames = Some(ElemNames(ctx.elems.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val memNames = Some(MemoryNames(ctx.mems.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val dataNames = Some(DataNames(ctx.data.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val globalNames = Some(GlobalNames(ctx.globals.zipWithIndex.flatMap {
      case (Def(SomeId(n), _), idx) => Some(idx -> n)
      case _                        => None
    }.toMap))
    val localNames = Some(LocalNames(ctx.localNames.zipWithIndex.map {
      case (locals, fidx) =>
        (fidx, locals.zipWithIndex.flatMap {
          case (SomeId(n), idx) => Some(idx -> n)
          case _                => None
        }.toMap)
    }.toMap))
    val labelNames = Some(LabelNames(ctx.labelNames.zipWithIndex.map {
      case (labels, fidx) =>
        (fidx, labels.zipWithIndex.flatMap {
          case (SomeId(n), idx) => Some(idx -> n)
          case _                => None
        }.toMap)
    }.toMap))
    val names = Names(
      Vector(moduleName, funcNames, typeNames, tableNames, memNames, globalNames, localNames, labelNames).flatten)
    NameSectionHandler.codec.encode(names) match {
      case Attempt.Successful(bv) => F.pure(r.Section.Custom("name", bv))
      case Attempt.Failure(err)   => F.raiseError(new TextCompilerException(err.messageWithContext, Seq()))
    }
  }
}

