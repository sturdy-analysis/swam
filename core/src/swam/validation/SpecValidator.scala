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
package validation

import cats._
import cats.implicits._
import fs2._
import swam.NumType
import swam.NumType.I32
import swam.binary.WasmCodec.globals
import swam.syntax._
import swam.traversal._

private class SpecValidator[F[_]](dataHardMax: Int)(implicit F: MonadError[F, Throwable]) extends Validator[F] {

  private type Ctx = Context[F]

  private def validateAll[T](elements: Vector[T], validation: T => F[Unit]): F[Unit] =
    F.tailRecM(0) { idx =>
      if (idx < elements.size)
        validation(elements(idx)).map(_ => Left(idx + 1))
      else
        F.pure(Right(()))
    }

  private def validateAll[T](elements: Vector[T], ctx: Ctx, validation: (T, Ctx) => F[Unit]): F[Unit] = {
    F.tailRecM(0) { idx =>
      if (idx < elements.size)
        validation(elements(idx), ctx).map(_ => Left(idx + 1))
      else
        F.pure(Right(()))
    }
  }

  private object imported {

    def funcs(types: Vector[FuncType], imports: Vector[Import]): Vector[FuncType] = imports.collect {
      case Import.Function(_, _, idx) => types(idx)
    }

    def tables(imports: Vector[Import]): Vector[TableType] = imports.collect {
      case Import.Table(_, _, tpe) => tpe
    }

    def mems(imports: Vector[Import]): Vector[MemType] = imports.collect {
      case Import.Memory(_, _, tpe) => tpe
    }

    def globals(imports: Vector[Import]): Vector[GlobalType] = imports.collect {
      case Import.Global(_, _, tpe) => tpe
    }

    def tags(imports: Vector[Import]): Vector[TagType] = imports.collect {
      case Import.Tag(_, _, tag) => tag
    }

  }

  private type Acc = (Int, Vector[Int], Vector[Import], Int, Vector[TagType], Context[F])

  private object ctraverser extends Traverser[F, Ctx] {
    override val constTraverse = {
      case (ctx, AConst(t)) => F.pure(ctx.push(t))
    }

    override val unopTraverse = {
      case (ctx, Unop(t)) =>
        for {
          ctx <- ctx.pop(t)
        } yield ctx.push(t)
    }

    override val binopTraverse = {
      case (ctx, Binop(t)) =>
        for {
          ctx <- ctx.pop(t)
          ctx <- ctx.pop(t)
        } yield ctx.push(t)
    }

    override val testopTraverse = {
      case (ctx, Testop(t)) =>
        for {
          ctx <- ctx.pop(t)
        } yield ctx.push(NumType.I32)
    }

    override val relopTraverse = {
      case (ctx, Relop(t)) =>
        for {
          ctx <- ctx.pop(t)
          ctx <- ctx.pop(t)
        } yield ctx.push(NumType.I32)
    }

    override val convertopTraverse = {
      case (ctx, Convertop(from, to)) =>
        for {
          ctx <- ctx.pop(from)
        } yield ctx.push(to)
    }

    override val satConvertopTraverse = {
      case (ctx, SatConvertop(from, to)) =>
        for {
          ctx <- ctx.pop(from)
        } yield ctx.push(to)
    }

    // Vector Traverses
    override val v128ConstTraverse = {
      case (ctx, v128.Const(_)) => F.pure(ctx.push(VecType.V128))
    }

    override val vectorVUnopTraverse = {
      case (ctx, VVectorUnop(_)) =>
        for {
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
    }

    override val vectorVBinopTraverse = {
      case (ctx, VVectorBinop(_)) =>
        for {
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
    }

    override val vectorVTernopTraverse = {
      case (ctx, VVectorTernop(_)) =>
        for {
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
    }

    override val vectorVTestopTraverse = {
      case (ctx, VVectorTestop(_)) =>
        for {
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(NumType.I32)
    }

    override val i8x16SwizzleTraverse = {
      case (ctx, i8x16.Swizzle) =>
        for {
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
    }

    override val i8x16ShuffleTraverse = {
      case (ctx, i8x16.Shuffle(lanes)) =>
        if (lanes.exists(b => b >= 32 || b < 0)) {
          F.raiseError(new ValidationException(s"i8x16.shuffle lanes must be in the range [0, 31], but got $lanes."))
        } else {
          for {
            ctx <- ctx.pop(VecType.V128)
            ctx <- ctx.pop(VecType.V128)
          } yield ctx.push(VecType.V128)
        }
    }

    override val vectorSplatTraverse = {
      case (ctx, VectorSplat(shape, _)) =>
        val t = shape.unpack
        for {
          ctx <- ctx.pop(t)
        } yield ctx.push(VecType.V128)
    }

    override val vectorExtractLaneTraverse = {
      case (ctx, inst @ VectorExtractLane(shape, _)) =>
        if (inst.lane >= shape.dim || inst.lane < 0) {
          F.raiseError(new ValidationException(s"extract_lane lane $inst.lane must be < shape.dim $shape.dim."))
        } else {
          for {
            ctx <- ctx.pop(VecType.V128)
          } yield ctx.push(shape.unpack)
        }
    }

    override val vectorReplaceLaneTraverse = {
      case (ctx, inst @ VectorReplaceLane(shape, _)) =>
        if (inst.lane >= shape.dim || inst.lane < 0) {
          F.raiseError(new ValidationException(s"replace_lane lane $inst.lane must be < shape.dim $shape.dim."))
        } else {
          for {
            ctx <- ctx.pop(shape.unpack)
            ctx <- ctx.pop(VecType.V128)
          } yield ctx.push(VecType.V128)
        }
    }

    override val vectorUnopTraverse = {
      case (ctx, VectorUnop(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
      }
    }

    override val vectorBinopTraverse = {
      case (ctx, VectorBinop(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
      }
    }

    override val vectorRelopTraverse = {
      case (ctx, VectorRelop(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
      }
    }

    override val vectorShiftopTraverse = {
      case (ctx, VectorShiftop(_)) => {
        for {
          ctx <- ctx.pop(NumType.I32)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
      }
    }

    override val vectorTestopTraverse = {
      case (ctx, VectorTestop(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(NumType.I32)
      }
    }

    override val vectorConvertopTraverse = {
      case (ctx, VectorConvertop(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
      }
    }

    override val vectorNarrowTraverse = {
      case (ctx, VectorNarrow(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(VecType.V128)
      }
    }

    override val vectorBitmaskTraverse = {
      case (ctx, VectorBitmask(_)) => {
        for {
          ctx <- ctx.pop(VecType.V128)
        } yield ctx.push(NumType.I32)
      }
    }

    // Relaxed SIMD - binops: [v128 v128] -> [v128]
    private def relaxedBinopValidate(ctx: Context[F]): F[Context[F]] =
      for {
        ctx <- ctx.pop(VecType.V128)
        ctx <- ctx.pop(VecType.V128)
      } yield ctx.push(VecType.V128)

    // Relaxed SIMD - ternops: [v128 v128 v128] -> [v128]
    private def relaxedTernopValidate(ctx: Context[F]): F[Context[F]] =
      for {
        ctx <- ctx.pop(VecType.V128)
        ctx <- ctx.pop(VecType.V128)
        ctx <- ctx.pop(VecType.V128)
      } yield ctx.push(VecType.V128)

    // Relaxed SIMD - unops: [v128] -> [v128]
    private def relaxedUnopValidate(ctx: Context[F]): F[Context[F]] =
      for {
        ctx <- ctx.pop(VecType.V128)
      } yield ctx.push(VecType.V128)

    override val i8x16RelaxedSwizzleTraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val i8x16RelaxedLaneselectTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val i16x8RelaxedLaneselectTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val i32x4RelaxedLaneselectTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val i64x2RelaxedLaneselectTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val i32x4RelaxedTruncF32x4STraverse = { case (ctx, _) => relaxedUnopValidate(ctx) }
    override val i32x4RelaxedTruncF32x4UTraverse = { case (ctx, _) => relaxedUnopValidate(ctx) }
    override val i32x4RelaxedTruncF64x2SZeroTraverse = { case (ctx, _) => relaxedUnopValidate(ctx) }
    override val i32x4RelaxedTruncF64x2UZeroTraverse = { case (ctx, _) => relaxedUnopValidate(ctx) }
    override val f32x4RelaxedMaddTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val f32x4RelaxedNmaddTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val f64x2RelaxedMaddTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val f64x2RelaxedNmaddTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }
    override val f32x4RelaxedMinTraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val f32x4RelaxedMaxTraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val f64x2RelaxedMinTraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val f64x2RelaxedMaxTraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val i16x8RelaxedQ15MulrSTraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val i16x8RelaxedDotI8x16I7x16STraverse = { case (ctx, _) => relaxedBinopValidate(ctx) }
    override val i32x4RelaxedDotI8x16I7x16AddSTraverse = { case (ctx, _) => relaxedTernopValidate(ctx) }

    override val dropTraverse = {
      case (ctx, Drop) =>
        for {
          ctx <- ctx.pop
        } yield ctx._2
    }

    override val selectTraverse = {
      case (ctx, Select) =>
        for {
          ctx <- ctx.pop(NumType.I32)
          ctx <- ctx.pop
          (t, ctxb) = ctx
          _ <- t match {
            case Val(_: NumType) => F.unit
            case Val(_: VecType) => F.unit
            case Unknown if ctxb.unreachable => F.unit
            case _ =>
              F.raiseError(new ValidationException(s"select must return a numeric type, but got $t."))
          }
          ctx <- ctxb.pop(t)
        } yield ctx.push(t)
    }

    override val selectReturnsTraverse = {
      case (ctx, SelectReturns(t)) =>
        if (t.length != 1) {
          F.raiseError(new ValidationException(s"select must return exactly one value, but got ${t.length}."))
        }
        for {
          ctx <- ctx.pop(NumType.I32)
          ctx <- ctx.pop(t.head)
          ctx <- ctx.pop(t.head)
        } yield ctx.push(t.head)
    }

    override val localGetTraverse = {
      case (ctx, LocalGet(x)) =>
        ctx.locals.lift(x) match {
          case Some(t) => F.pure(ctx.push(t))
          case None =>
            F.raiseError(new ValidationException(s"unknown local $x."))
        }
    }

    override val localSetTraverse = {
      case (ctx, LocalSet(x)) =>
        ctx.locals.lift(x) match {
          case Some(t) => for (ctx <- ctx.pop(t)) yield ctx
          case None =>
            F.raiseError(new ValidationException(s"unknown local $x."))
        }
    }

    override val localTeeTraverse = {
      case (ctx, LocalTee(x)) =>
        ctx.locals.lift(x) match {
          case Some(t) =>
            for (ctx <- ctx.pop(t)) yield ctx.push(t)
          case None =>
            F.raiseError(new ValidationException(s"unknown local $x."))
        }
    }

    override val globalGetTraverse = {
      case (ctx, GlobalGet(x)) =>
        ctx.globals.lift(x) match {
          case Some(GlobalType(t, _)) => F.pure(ctx.push(t))
          case None =>
            F.raiseError(new ValidationException(s"unknown global $x."))
        }
    }

    override val globalSetTraverse = {
      case (ctx, GlobalSet(x)) =>
        ctx.globals.lift(x) match {
          case Some(GlobalType(t, Mut.Var)) => for (ctx <- ctx.pop(t)) yield ctx
          case Some(_) =>
            F.raiseError(new ValidationException(s"global variable $x is not mutable"))
          case None =>
            F.raiseError(new ValidationException(s"unknown global $x."))
        }
    }

    override val tableGetTraverse = {
      case (ctx, TableGet(x)) =>
        ctx.tables.lift(x) match {
          case Some(TableType(reftype, _)) => reftype match {
            case ReferenceType.FuncRef => for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(ReferenceType.FuncRef)
            case ReferenceType.ExternRef => for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(ReferenceType.ExternRef)
            case ReferenceType.ExnRef => for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(ReferenceType.ExnRef)
            case _ => F.raiseError(new ValidationException(s"expected FuncRef but got $reftype."))
          }
          case None =>
            F.raiseError(new ValidationException(s"unknown table $x."))
        }
    }

    override val tableSetTraverse = {
      case (ctx, TableSet(x)) =>
        ctx.tables.lift(x) match {
          case Some(TableType(reftype, limits)) =>
            reftype match {
              case ReferenceType.FuncRef => for (ctx <- ctx.pop(reftype); ctx <- ctx.pop(NumType.I32)) yield ctx
              case ReferenceType.ExternRef => for (ctx <- ctx.pop(reftype); ctx <- ctx.pop(NumType.I32)) yield ctx
              case ReferenceType.ExnRef => for (ctx <- ctx.pop(reftype); ctx <- ctx.pop(NumType.I32)) yield ctx
              case _ => F.raiseError(new ValidationException(s"expected FuncRef but got $reftype."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown table $x."))
        }
    }

    override val tableSizeTraverse = {
      case (ctx, TableSize(x)) =>
        ctx.tables.lift(x) match {
          case Some(TableType(reftype, _)) => reftype match {
            case ReferenceType.FuncRef => F.pure(ctx.push(I32))
            case ReferenceType.ExternRef => F.pure(ctx.push(I32))
            case ReferenceType.ExnRef => F.pure(ctx.push(I32))
            case _ => F.raiseError(new ValidationException(s"expected FuncRef but got $reftype."))
          }
          case None =>
            F.raiseError(new ValidationException(s"unknown table $x."))
        }
    }

    override val tableGrowTraverse = {
      case (ctx, TableGrow(x)) =>
        ctx.tables.lift(x) match {
          case Some(TableType(reftype, _)) =>
            reftype match {
              case ReferenceType.FuncRef => for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(reftype)) yield ctx.push(NumType.I32)
              case ReferenceType.ExternRef => for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(reftype)) yield ctx.push(NumType.I32)
              case ReferenceType.ExnRef => for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(reftype)) yield ctx.push(NumType.I32)
              case _ => F.raiseError(new ValidationException(s"expected FuncRef but got $reftype."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown table $x."))
        }
    }

    override val tableFillTraverse = {
      case (ctx, TableFill(x)) =>
        ctx.tables.lift(x) match {
          case Some(TableType(reftype, limits)) =>
            reftype match {
              case ReferenceType.FuncRef => for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(reftype); ctx <- ctx.pop(NumType.I32)) yield ctx
              case ReferenceType.ExternRef => for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(reftype); ctx <- ctx.pop(NumType.I32)) yield ctx
              case ReferenceType.ExnRef => for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(reftype); ctx <- ctx.pop(NumType.I32)) yield ctx
              case _ => F.raiseError(new ValidationException(s"expected FuncRef but got $reftype."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown table $x."))
        }
    }

    override val tableCopyTraverse = {
      case (ctx, TableCopy(x, y)) =>
        ctx.tables.lift(x) match {
          case Some(TableType(reftypeX, _)) =>
            ctx.tables.lift(y) match {
              case Some(TableType(reftypeY, _)) =>
                if (reftypeX != reftypeY)
                  F.raiseError(new ValidationException(s"table $x has type $reftypeX, but table $y has type $reftypeY."))
                else {
                  for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(NumType.I32)) yield ctx
                }
              case None =>
                F.raiseError(new ValidationException(s"unknown table $y."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown table $x."))
        }
    }

    override val tableInitTraverse = {
      case (ctx, TableInit(elemIdx, tabIdx)) =>
        ctx.elems.lift(elemIdx) match {
          case Some(Elem(reftype, _, _)) =>
            ctx.tables.lift(tabIdx) match {
              case Some(TableType(reftypeTab, _)) =>
                if (reftypeTab != reftype) {
                  F.raiseError(new ValidationException(s"table $tabIdx has type $reftypeTab, but elem segment $elemIdx has type $reftype."))
                } else {
                  for (ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(NumType.I32); ctx <- ctx.pop(NumType.I32)) yield ctx
                }
              case None =>
                F.raiseError(new ValidationException(s"unknown table $tabIdx."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown elem $elemIdx."))
        }
    }

    override val elemDropTraverse = {
      case (ctx, ElemDrop(x)) =>
        ctx.elems.lift(x) match {
          case Some(Elem(_, _, _)) =>
            F.pure(ctx)
          case None =>
            F.raiseError(new ValidationException(s"unknown elem segment $x."))
        }
    }

    override val refNullTraverse = {
      case (ctx, RefNull(x)) =>
        x match {
          case ReferenceType.FuncRef                   => F.pure(ctx.push(ReferenceType.FuncRef))
          case ReferenceType.NullableConcreteFuncRef   => F.pure(ctx.push(ReferenceType.NullableConcreteFuncRef))
          case ReferenceType.ExternRef                 => F.pure(ctx.push(ReferenceType.ExternRef))
          case ReferenceType.ExnRef                    => F.pure(ctx.push(ReferenceType.ExnRef))
          case _ => F.raiseError(new ValidationException(s"expected ReferenceType but got $x."))
        }
    }

    override val refIsNullTraverse = {
      case (ctx, RefIsNull) =>
        ctx.pop.flatMap {
          case (Val(ReferenceType.FuncRef), ctx1)   => F.pure(ctx1.push(NumType.I32))
          case (Val(ReferenceType.ExternRef), ctx1) => F.pure(ctx1.push(NumType.I32))
          case (Val(ReferenceType.ExnRef), ctx1)        => F.pure(ctx1.push(NumType.I32))
          case (Val(ReferenceType.NonNullExnRef), ctx1) => F.pure(ctx1.push(NumType.I32))
          case (Unknown, ctx1) if ctx1.unreachable      => F.pure(ctx1.push(NumType.I32))
          case _ => F.raiseError(new ValidationException("ref.is_null must be applied to a reference type."))
        }
    }

    override val refFuncTraverse = {
      case (ctx, RefFunc(x)) =>
        ctx.liftFuncWithExclusion(x) match {
          case Some(FuncType(_, _)) => F.pure(ctx.push(ReferenceType.NonNullFuncRef))
          case _ =>
            F.raiseError(new ValidationException(s"unknown function $x."))
        }
    }

    override val refExternTraverse = {
      case (ctx, RefExtern(x)) =>
        F.pure(ctx.push(ReferenceType.ExternRef))
    }

    override val loadInstTraverse = {
      case (ctx, Load(t, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((BigInt(1) << align) <= (t.width / 8))
              for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(t)
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${t.width}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val v128LoadTraverse = {
      case (ctx, v128.Load(align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((BigInt(1) << align) <= (128 / 8))
              for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(VecType.V128)
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${128}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val loadNInstTraverse = {
      case (ctx, LoadN(t, n, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((1 << align) <= n / 8)
              for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(t)
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than $n."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val vectorLoadNxMInstTraverse = {
      case (ctx, LoadVector(shape, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if((BigInt(1)) << align <= (shape.N / 8) * shape.M)
              for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(VecType.V128)
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${shape.N / 8 * shape.M}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val vectorLoadSplatInstTraverse = {
      case (ctx, LoadVectorSplat(shape, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if((BigInt(1)) << align <= (shape.N / 8))
              for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(VecType.V128)
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${shape.N / 8}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val vectorLoadZeroInstTraverse = {
      case (ctx, LoadVectorZero(shape, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if((BigInt(1)) << align <= (shape.N / 8))
              for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(VecType.V128)
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${shape.N / 8}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val vectorLoadLaneInstTraverse = {
      case (ctx, LoadVectorLane(width, laneIdx, align, offset)) =>
        if (laneIdx >= 128 / width) {
          F.raiseError(new ValidationException(s"load_vector_lane lane index $laneIdx must be < ${128 / width}."))
        } else {
          ctx.mems.lift(0) match {
            case Some(_) =>
              if ((BigInt(1)) << align <= (width / 8))
                for {
                  ctx <- ctx.pop(VecType.V128)
                  ctx <- ctx.pop(NumType.I32)
                } yield ctx.push(VecType.V128)
              else
                F.raiseError(new ValidationException(s"alignment must not be larger than ${width / 8}."))
            case None =>
              F.raiseError(new ValidationException("unknown memory 0."))
          }
        }
    }

    override val storeInstTraverse = {
      case (ctx, Store(t, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((1 << align) <= t.width / 8)
              for {
                ctx <- ctx.pop(t)
                ctx <- ctx.pop(NumType.I32)
              } yield ctx
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${t.width}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val v128StoreTraverse = {
      case (ctx, v128.Store(align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((1 << align) <= 128 / 8)
              for {
                ctx <- ctx.pop(VecType.V128)
                ctx <- ctx.pop(NumType.I32)
              } yield ctx
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${128}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val storeNInstTraverse = {
      case (ctx, StoreN(t, n, align, offset)) =>
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((1 << align) <= n / 8)
              for {
                ctx <- ctx.pop(t)
                ctx <- ctx.pop(NumType.I32)
              } yield ctx
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than $n."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val vectorStoreLaneInstTraverse = {
      case (ctx, StoreVectorLane(width, laneIdx, align, offset)) =>
        if (laneIdx >= 128 / width) {
          F.raiseError(new ValidationException(s"store_vector_lane lane index $laneIdx must be < ${128 / width}."))
        }
        ctx.mems.lift(0) match {
          case Some(_) =>
            if ((BigInt(1)) << align <= (width / 8))
              for {
                ctx <- ctx.pop(VecType.V128)
                ctx <- ctx.pop(NumType.I32)
              } yield ctx
            else
              F.raiseError(new ValidationException(s"alignment must not be larger than ${width / 8}."))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val memorySizeTraverse = {
      case (ctx, MemorySize) =>
        ctx.mems.lift(0) match {
          case Some(_) => F.pure(ctx.push(NumType.I32))
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val memoryGrowTraverse = {
      case (ctx, MemoryGrow) =>
        ctx.mems.lift(0) match {
          case Some(_) => for (ctx <- ctx.pop(NumType.I32)) yield ctx.push(NumType.I32)
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val memoryFillTraverse = {
      case (ctx, MemoryFill) =>
        ctx.mems.lift(0) match {
          case Some(_) => for {
            ctx <- ctx.pop(NumType.I32)
            ctx <- ctx.pop(NumType.I32)
            ctx <- ctx.pop(NumType.I32)
          } yield ctx
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val memoryCopyTraverse = {
      case (ctx, MemoryCopy) =>
        ctx.mems.lift(0) match {
          case Some(_) => for {
            ctx <- ctx.pop(NumType.I32)
            ctx <- ctx.pop(NumType.I32)
            ctx <- ctx.pop(NumType.I32)
          } yield ctx
          case None =>
            F.raiseError(new ValidationException("unknown memory 0."))
        }
    }

    override val memoryInitTraverse = {
      case (ctx, MemoryInit(x)) =>
        if(ctx.dataCount.isEmpty) {
          F.raiseError(new ValidationException("data count must be defined when using memory.init."))
        } else {
          ctx.datas.lift(x) match {
            case Some(_) => for {
              ctx <- ctx.pop(NumType.I32)
              ctx <- ctx.pop(NumType.I32)
              ctx <- ctx.pop(NumType.I32)
            } yield ctx
            case None =>
              F.raiseError(new ValidationException(s"unknown data $x."))
          }
        }
    }

    override val dataDropTraverse = {
      case (ctx, DataDrop(x)) =>
        if (ctx.dataCount.isEmpty) {
          F.raiseError(new ValidationException("data count must be defined when using data.drop."))
        } else {
          ctx.datas.lift(x) match {
            case Some(Data(_, _)) =>
              F.pure(ctx)
            case None =>
              F.raiseError(new ValidationException(s"unknown data segment $x."))
          }
        }
    }

    override val unreachableTraverse = {
      case (ctx, Unreachable) =>
        F.pure(ctx.markUnreachable)
    }

    override val blockPrepare = {
      case (ctx, Block(bt, _)) =>
        for {
          params <- bt.params(ctx.types).liftTo[F](new ValidationException(s"unknown block type $bt"))
          _ <- ctx.pop(params)
          ctx <- ctx.enterContext(bt, false)
        } yield ctx
    }

    override val blockTraverse = {
      case (ctx, Block(bt@BlockType.ValueType(tpe), instr)) =>
        for {
          ctx <- ctx.pop(tpe)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpe)
      case (ctx, Block(bt@BlockType.NoType, instr)) =>
        for {
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx
      case (ctx, Block(bt@BlockType.FunctionType(fidx), instr)) =>
        val tpes = ctx.types(fidx).t
        for {
          ctx <- ctx.pop(tpes)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpes)
    }



    override val loopPrepare = {
      case (ctx, Loop(bt, _)) =>
        for {
          params <- bt.params(ctx.types).liftTo[F](new ValidationException(s"unknown loop type $bt"))
          _ <- ctx.pop(params)
          ctx <- ctx.enterContext(bt, true)
        } yield ctx
    }

    override val loopTraverse = {
      case (ctx, Loop(bt@BlockType.ValueType(tpe), instr)) =>
        for {
          ctx <- ctx.pop(tpe)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpe)
      case (ctx, Loop(bt@BlockType.NoType, instr)) =>
        for {
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx
      case (ctx, Loop(bt@BlockType.FunctionType(fidx), instr)) =>
        val tpes = ctx.types(fidx).t
        for {
          ctx <- ctx.pop(tpes)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpes)
    }

    override val thenPrepare = {
      case (ctx, If(bt, _, _)) =>
        for {
          ctx <- ctx.pop(NumType.I32)
          params <- bt.params(ctx.types).liftTo[F](new ValidationException(s"unknown if type $bt"))
          _ <- ctx.pop(params)
          ctx <- ctx.enterContext(bt, false)
        } yield ctx
    }

    // validate and leave the then context
    override val elsePrepare = {
      case (ctx, If(bt@BlockType.ValueType(tpe), _, _)) =>
        for {
          ctx <- ctx.pop(tpe)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, false)
          // no need to revalidate the parameter types
          ctx <- ctx.enterContext(bt, false)
        } yield ctx
      case (ctx, If(bt@BlockType.NoType, thenInst, elseInst)) =>
        for {
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, false)
          // no need to revalidate the parameter types
          ctx <- ctx.enterContext(bt, false)
        } yield ctx
      case (ctx, If(bt@BlockType.FunctionType(fidx), thenInst, elseInst)) =>
        val tpes = ctx.types(fidx).t
        for {
          ctx <- ctx.pop(tpes)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, false)
          // no need to revalidate the parameter types
          ctx <- ctx.enterContext(bt, false)
        } yield ctx
    }

    // validate and leave the else context
    override val ifTraverse = {
      case (ctx, If(bt@BlockType.ValueType(tpe), thenInst, elseInst)) =>
        for {
          ctx <- ctx.pop(tpe)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpe)
      case (ctx, If(bt@BlockType.NoType, thenInst, elseInst)) =>
        for {
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx
      case (ctx, If(bt@BlockType.FunctionType(fidx), thenInst, elseInst)) =>
        val tpes = ctx.types(fidx).t
        for {
          ctx <- ctx.pop(tpes)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpes)
    }

    override val brTraverse = {
      case (ctx, Br(l)) =>
        ctx.labels.lift(l) match {
          case Some(ResultType(tpes)) =>
            for (ctx <- ctx.pop(tpes)) yield ctx.markUnreachable
          case None =>
            F.raiseError(new ValidationException(s"unknown label $l."))
        }
    }

    override val brIfTraverse = {
      case (ctx, BrIf(l)) =>
        ctx.labels.lift(l) match {
          case Some(ResultType(tpes)) =>
            for {
              ctx <- ctx.pop(NumType.I32)
              ctx <- ctx.pop(tpes)
            } yield ctx.push(tpes)
          case None =>
            F.raiseError(new ValidationException(s"unknown label $l."))
        }
    }

    override val brTableTraverse = {
      case (ctx, BrTable(table, lbl)) =>
        ctx.labels.lift(lbl) match {
          case rt@Some(ResultType(tpes)) =>
            if (table.forall(ctx.labels.lift(_) == rt))
              for {
                ctx <- ctx.pop(NumType.I32)
                ctx <- ctx.pop(tpes)
              } yield ctx.markUnreachable
            else if (ctx.unreachable) {
              if (table.exists { elem =>
                ctx.labels.lift(elem) match {
                  case Some(ResultType(tpe)) => tpe.isEmpty
                  case _ => false
                }
              })
                F.raiseError(new ValidationException("cannot bottom-meet empty label in unreachable brTable."))
              else
                for {
                  ctx <- ctx.pop(NumType.I32)
                  ctx <- ctx.pop(tpes)
                } yield ctx.markUnreachable
            } else
              F.raiseError(new ValidationException(
                s"all table labels must be of the same return types ${tpes.mkString("[", ", ", "]")}."))
          case None =>
            F.raiseError(new ValidationException(s"unknown label $lbl."))
        }
    }

    override val returnTraverse = {
      case (ctx, Return) =>
        ctx.ret match {
          case Some(ResultType(tpes)) =>
            for (ctx <- ctx.pop(tpes)) yield ctx.markUnreachable
          case None =>
            F.raiseError(new ValidationException("return must occur in a function context."))
        }
    }

    override val callTraverse = {
      case (ctx, Call(x)) =>
        ctx.funcs.lift(x) match {
          case Some(FuncType(ins, outs)) =>
            for (ctx <- ctx.pop(ins)) yield ctx.push(outs)
          case None =>
            F.raiseError(new ValidationException(s"unknown function $x."))
        }
    }

    override val returnCallTraverse = {
      case (ctx, ReturnCall(x)) =>
        ctx.funcs.lift(x) match {
          case Some(FuncType(ins, outs)) =>
            ctx.ret match {
              case Some(ResultType(retTpes)) if outs == retTpes =>
                for (ctx <- ctx.pop(ins)) yield ctx.markUnreachable
              case Some(ResultType(retTpes)) =>
                F.raiseError(new ValidationException(s"return_call type mismatch: callee returns $outs but function returns $retTpes."))
              case None =>
                F.raiseError(new ValidationException(s"return_call outside of function."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown function $x."))
        }
    }

    override val returnCallRefTraverse = {
      case (ctx, ReturnCallRef(x)) =>
        ctx.types.lift(x) match {
          case Some(FuncType(ins, outs)) =>
            ctx.ret match {
              case Some(ResultType(retTpes)) if ResultType(outs) <:< ResultType(retTpes) =>
                for {
                  ctx <- ctx.pop(ReferenceType.NullableConcreteFuncRef)
                  ctx <- ctx.pop(ins)
                } yield ctx.markUnreachable
              case Some(ResultType(retTpes)) =>
                F.raiseError(new ValidationException(s"return_call_ref type mismatch: callee returns $outs but function returns $retTpes."))
              case None =>
                F.raiseError(new ValidationException(s"return_call_ref outside of function."))
            }
          case None =>
            F.raiseError(new ValidationException(s"unknown type $x."))
        }
    }

    override val returnCallIndirectTraverse = {
      case (ctx, ReturnCallIndirect(tableIdx, typeIdx)) =>
        ctx.tables.lift(tableIdx) match {
          case Some(TableType(ReferenceType.FuncRef, _)) =>
            ctx.types.lift(typeIdx) match {
              case Some(FuncType(ins, outs)) =>
                ctx.ret match {
                  case Some(ResultType(retTpes)) if outs == retTpes =>
                    for {
                      ctx <- ctx.pop(NumType.I32)
                      ctx <- ctx.pop(ins)
                    } yield ctx.markUnreachable
                  case Some(ResultType(retTpes)) =>
                    F.raiseError(new ValidationException(s"return_call_indirect type mismatch: callee returns $outs but function returns $retTpes."))
                  case None =>
                    F.raiseError(new ValidationException(s"return_call_indirect outside of function."))
                }
              case _ =>
                F.raiseError(new ValidationException(s"unknown/unexpected type $typeIdx."))
            }
          case _ =>
            F.raiseError(new ValidationException(s"unknown table $tableIdx."))
        }
    }

    override val callIndirectTraverse = {
      case (ctx, CallIndirect(tableIdx, typeIdx)) =>
        ctx.tables.lift(tableIdx) match {
          case Some(TableType(ReferenceType.FuncRef, _)) =>
            ctx.types.lift(typeIdx) match {
              case Some(FuncType(ins, outs)) =>
                for {
                  ctx <- ctx.pop(NumType.I32)
                  ctx <- ctx.pop(ins)
                } yield ctx.push(outs)
              case _ =>
                F.raiseError(new ValidationException(s"unknown/unexpected type $typeIdx."))
            }
          case _ =>
            F.raiseError(new ValidationException(s"unknown table $tableIdx."))
        }
    }

    override val throwTraverse = {
      case (ctx, Throw(tagidx)) =>
        ctx.tags.lift(tagidx) match {
          case None => F.raiseError(new ValidationException(s"unknown tag $tagidx."))
          case Some(typeidx) => ctx.types.lift(typeidx) match {
            case Some(FuncType(params, results)) if results.isEmpty =>
              for { ctx <- ctx.pop(params) } yield ctx.markUnreachable
            case Some(FuncType(_, results)) =>
                F.raiseError(new ValidationException(s"tag type must have no results, but has ${results.size}."))
            case None =>
                F.raiseError(new ValidationException(s"unknown type $typeidx."))
          }
      }
    }

    override val throwRefTraverse = {
      case (ctx, ThrowRef) =>
        for { ctx <- ctx.pop(ReferenceType.ExnRef) } yield ctx.markUnreachable
    }

    private def validateCatchClause(ctx: Ctx, clause: CatchClause): F[Unit] =
      clause match {
        case CatchClause.Catch(tag, lbl) =>
          ctx.tags.lift(tag) match {
            case None =>
              F.raiseError(new ValidationException(s"unknown tag $tag."))
            case Some(typeidx) =>
              ctx.types.lift(typeidx) match {
                case Some(FuncType(_, results)) if results.nonEmpty =>
                  F.raiseError(new ValidationException(s"tag $tag type must have no results, but has ${results.size}."))
                case Some(FuncType(params, _)) =>
                  ctx.labels.lift(lbl) match {
                    case None =>
                      F.raiseError(new ValidationException(s"unknown label $lbl."))
                    case Some(labelType) =>
                      if (ResultType(params) <:< labelType) F.unit
                      else F.raiseError(new ValidationException(
                        s"catch tag $tag params $params do not match label $lbl type $labelType."))
                  }
                case None =>
                  F.raiseError(new ValidationException(s"unknown type $typeidx."))
              }
          }
        case CatchClause.CatchRef(tag, lbl) =>
          ctx.tags.lift(tag) match {
            case None =>
              F.raiseError(new ValidationException(s"unknown tag $tag."))
            case Some(typeidx) =>
              ctx.types.lift(typeidx) match {
                case Some(FuncType(_, results)) if results.nonEmpty =>
                  F.raiseError(new ValidationException(s"tag $tag type must have no results, but has ${results.size}."))
                case Some(FuncType(params, _)) =>
                  ctx.labels.lift(lbl) match {
                    case None =>
                      F.raiseError(new ValidationException(s"unknown label $lbl."))
                    case Some(labelType) =>
                      // catch_ref pushes params ++ [(ref exn)] onto the label's stack,
                      // so the label type must match params :+ NonNullExnRef (not just params).
                      if (ResultType(params :+ ReferenceType.NonNullExnRef) <:< labelType) F.unit
                      else F.raiseError(new ValidationException(
                        s"catch_ref tag $tag params $params do not match label $lbl type $labelType."))
                  }
                case None =>
                  F.raiseError(new ValidationException(s"unknown type $typeidx."))
              }
          }
        case CatchClause.CatchAll(lbl) =>
          ctx.labels.lift(lbl) match {
            case None => F.raiseError(new ValidationException(s"unknown label $lbl."))
            case Some(labelType) =>
              if (ResultType(Vector()) <:< labelType) F.unit
              else F.raiseError(new ValidationException(
                s"catch_all label $lbl type $labelType must accept []."))
          }
        case CatchClause.CatchAllRef(lbl) =>
          // catch_all_ref pushes only [(ref exn)] onto the label's stack.
          ctx.labels.lift(lbl) match {
            case None => F.raiseError(new ValidationException(s"unknown label $lbl."))
            case Some(labelType) =>
              if (ResultType(Vector(ReferenceType.NonNullExnRef)) <:< labelType) F.unit
              else F.raiseError(new ValidationException(
                s"catch_all_ref label $lbl type $labelType must accept [exnref]."))
          }
      }

    override val tryTablePrepare = {
      case (ctx, TryTable(bt, catches, _)) =>
        for {
          _ <- catches.traverse_(validateCatchClause(ctx, _))
          params <- bt.params(ctx.types).liftTo[F](new ValidationException(s"unknown block type $bt"))
          _ <- ctx.pop(params)
          ctx <- ctx.enterContext(bt, false)
        } yield ctx
    }

    override val tryTableTraverse = {
      case (ctx, TryTable(bt@BlockType.ValueType(tpe), _, _)) =>
        for {
          ctx <- ctx.pop(tpe)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpe)
      case (ctx, TryTable(bt@BlockType.NoType, _, _)) =>
        for {
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx
      case (ctx, TryTable(bt@BlockType.FunctionType(idx), _, _)) =>
        val tpes = ctx.types(idx).t
        for {
          ctx <- ctx.pop(tpes)
          _ <- ctx.emptyOperands
          ctx <- ctx.leaveContext(bt, true)
        } yield ctx.push(tpes)
    }
  }

  private object straverser extends SectionTraverser[F, Acc] {

    // custom sections are not validated, so no override here for them

    def validateFuncType(tpe: FuncType): F[Unit] =
      F.pure(())

    def validateData(data: Data, ctx: Ctx): F[Unit] = {
      val Data(_, mode) = data
      mode match {
        case DataMode.Active(memIdx, offset) =>
          ctx.mems.lift(memIdx) match {
            case Some(_) =>
              for {
                _ <- validateInitExpr(offset, ctx, NumType.I32)
              } yield ()
            case None =>
              F.raiseError(new ValidationException(s"unknown memory $memIdx."))
          }
        case DataMode.Passive =>
          F.pure(())
      }
    }

    def validateStart(start: FuncIdx, ctx: Ctx): F[Unit] =
      ctx.funcs.lift(start) match {
        case Some(FuncType(Vector(), Vector())) =>
          F.pure(())
        case Some(_) =>
          F.raiseError(new ValidationException(s"start function cannot have parameters nor return any value."))
        case None =>
          F.raiseError(new ValidationException(s"unknown function $start."))
      }

    def validateImport(imp: Import, ctx: Ctx): F[Unit] =
      imp match {
        case Import.Function(_, _, idx) =>
          if (ctx.types.isDefinedAt(idx))
            F.pure(())
          else
            F.raiseError(new ValidationException(s"unknown function type $idx."))
        case Import.Tag(_, _, idx) =>
          validateTag(idx, ctx)
        case Import.Table(_, _, table) =>
          validateTableType(table)
        case Import.Memory(_, _, mem) =>
          validateMemType(mem)
        case Import.Global(_, _, _) =>
          F.pure(())
      }

    def validateExport(exp: Export, ctx: Ctx): F[Unit] =
      exp match {
        case Export(_, ExternalKind.Function, idx) =>
          if (ctx.funcs.isDefinedAt(idx))
            F.pure(())
          else
            F.raiseError(new ValidationException(s"unknown function $idx."))
        case Export(_, ExternalKind.Table, idx) =>
          if (ctx.tables.isDefinedAt(idx))
            F.pure(())
          else
            F.raiseError(new ValidationException(s"unknown table $idx."))
        case Export(_, ExternalKind.Memory, idx) =>
          if (ctx.mems.isDefinedAt(idx))
            F.pure(())
          else
            F.raiseError(new ValidationException(s"unknown memory $idx."))
        case Export(_, ExternalKind.Global, idx) =>
          ctx.globals.lift(idx) match {
            case Some(_) => F.pure(())
            case None => F.raiseError(new ValidationException(s"unknown global $idx."))
          }
        case Export(_, ExternalKind.Tag, idx) =>
          ctx.tags.lift(idx) match {
            case Some(_) => F.pure(())
            case None => F.raiseError(new ValidationException(s"unknown tag $idx."))
          }
      }

    def validateLimits(limits: Limits): F[Unit] =
      limits match {
        case Limits(min, Some(max)) =>
          if (max < 0 && min < Int.MaxValue) {
            // max is parsed as unsigned, however 0xffff_ffff cannot be represented as a Scala Int and wraps to -1. Todo: change ui32 representation to long?
            F.pure(())
          } else if (min < 0 && max >= 0) {
            F.raiseError(new ValidationException(s"limits maximum must be greater or equal to minimum ($max < Int.MaxValue)."))
          }
          else if (max < min)
            F.raiseError(new ValidationException(s"limits maximum must be greater or equal to minimum ($max < $min)."))
          else
            F.pure(())
        case _ => F.pure(())
      }

    def validateMemType(tpe: MemType): F[Unit] =
      for {
        _ <- validateLimits(tpe.limits)
        _ <- validateHardMax(tpe.limits.min)
        _ <- validateHardMax(tpe.limits.max)
      } yield ()

    def validateHardMax(i: Option[Int]): F[Unit] =
      i match {
        case Some(i) => validateHardMax(i)
        case None => F.pure(())
      }

    def validateHardMax(i: Int): F[Unit] =
      if (i < 0 || i > dataHardMax)
        F.raiseError(new ValidationException(s"memory size may not exceed $dataHardMax pages"))
      else
        F.pure(())

    def validateTableType(tpe: TableType): F[Unit] =
      validateLimits(tpe.limits)

    def validateElemType(tpe: ReferenceType): F[Unit] =
      F.pure(())

    def validateExpr(ctx: Ctx, expr: Expr): F[Ctx] =
      expr.foldM(ctx)(ctraverser.run(_, _))

    private def excludeFunc(ctx: Ctx, idx: FuncIdx): Ctx = {
      // functions that are declared in declarative elements are not excluded
      if (ctx.elems.iterator
        .filter(_.mode == ElemMode.Declarative())
        .flatMap(_.init).exists(expr => expr.exists(i => i match {
          case RefFunc(x) if x == idx => true
          case _ => false
        }))
      ){
        ctx
      } else {
        ctx.copy[F](excludedFuncs = ctx.excludedFuncs + idx)
      }
    }

    def validateFunction(func: Func, ctx: Ctx): F[Unit] = {
      val Func(idx, tpe, locals, body) = func
      ctx.types.lift(tpe) match {
        case Some(FuncType(ins, out)) =>
          // exclude the "inline" function from the context, so that it cannot use itself in its body
          val ctx1 = excludeFunc(ctx, idx)
          for {
            ctxb <- validateExpr(ctx1.copy[F](locals = ins ++ locals,
              labels = Vector(ResultType(out)),
              ret = Some(ResultType(out)),
              operands = Nil),
              body)
            ctxb <- ctxb.pop(out)
            _ <- ctxb.emptyOperands
          } yield (ctx1.copy(excludedFuncs = Set.empty))
        case None =>
          F.raiseError(new ValidationException(s"unknown type $tpe."))
      }
    }

    def validateGlobalType(tpe: GlobalType): F[Unit] =
      F.pure(())

    def validateGlobal(global: Global, ctx: Ctx): F[Unit] = {
      val Global(gtpe@GlobalType(tpe, _), init) = global
      for {
        _ <- validateGlobalType(gtpe)
        _ <- validateConst(init, ctx)
        ctx <- validateExpr(ctx, init)
        ctx <- ctx.pop(tpe)
        _ <- ctx.emptyOperands
      } yield ()
    }

    def validateTag(tag: TagType, ctx: Ctx): F[Unit] = {
      ctx.types.lift(tag) match {
        case Some(FuncType(_, results)) if results.isEmpty =>
          F.pure(())
        case Some(FuncType(_, results)) =>
          F.raiseError(new ValidationException(s"tag type must have no results, but has ${results.size}."))
        case None =>
          F.raiseError(new ValidationException(s"unknown type $tag."))
      }
    }

    def validateInitExpr(expr: Expr, ctx: Ctx, expectedType: ValType): F[Unit] =
      for {
        _ <- validateConst(expr, ctx)
        ctx1 <- validateExpr(ctx, expr)
        ctx2 <- ctx1.pop(expectedType)
        _ <- ctx2.emptyOperands
      } yield ()

    def validateElem(elem: Elem, ctx: Ctx): F[Unit] = {
      val Elem(reftype, init, mode) = elem
      mode match {
        case ElemMode.Active(table, offset) =>
          for {
            _ <- validateConst(offset, ctx)
            ctx <- validateExpr(ctx, offset)
            ctx <- ctx.pop(NumType.I32)
            _ <- ctx.emptyOperands
            _ <- validateElemType(reftype)
            _ <- ctx.tables.lift(table) match {
              case Some(TableType(tabType, _)) =>
                if (tabType != reftype)
                  F.raiseError(new ValidationException(s"table $table has type $tabType, but expected $reftype."))
                else
                  init.toList.traverse_(expr => validateInitExpr(expr = expr, ctx = ctx, expectedType = reftype))
              case None => F.raiseError(new ValidationException(s"unknown table $table"))
            }
          } yield ()

        case ElemMode.Passive() =>
          init.toList.traverse_(expr => validateInitExpr(expr = expr, ctx = ctx, expectedType = reftype))

        case ElemMode.Declarative() =>
          init.toList.traverse_(expr => validateInitExpr(expr = expr, ctx = ctx, expectedType = reftype))
      }
    }


    def validateConst(instr: Vector[Inst], ctx: Ctx): F[Unit] =
      F.tailRecM((0, ctx)) {
        case (idx, ctx) =>
          if (idx < instr.size)
            validateConst(instr(idx), ctx).map(_ => Left((idx + 1, ctx)))
          else
            F.pure(Right(()))
      }

    def validateConst(instr: Inst, ctx: Ctx): F[Unit] =
      instr match {
        case AConst(_) => F.pure(())
        case v128.Const(_) => F.pure(())
        case RefFunc(_) => F.pure(())
        case RefExtern(_) => F.pure(())
        case RefNull(_) => F.pure(())
        // Only immutable, imported globals can be used in constant expressions
        case GlobalGet(x) =>
          ctx.importedGlobals.lift(x) match {
            case Some(GlobalType(_, mut)) =>
              mut match {
                case Mut.Const => F.pure(())
                case Mut.Var =>
                  F.raiseError(new ValidationException(s"global variable $x is not constant."))
              }
            case None =>
              F.raiseError(new ValidationException(s"unknown global $x."))
          }
        case _ =>
          F.raiseError(new ValidationException(s"non constant instruction $instr."))
      }

    override val typesTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Types(functypes)) =>
        for (_ <- validateAll(functypes, validateFuncType))
          yield (sec.id, tpes, imports, codes, tags, ctx.copy[F](types = functypes))
    }

    override val importsTraverse = {
      case ((idx, tpes, _, codes, tags, ctx), sec@Section.Imports(imports)) =>
        for (_ <- validateAll(imports, ctx, validateImport))
          yield {
            val ctx1 = ctx.copy[F](
              funcs = imported.funcs(ctx.types, imports),
              tables = imported.tables(imports),
              mems = imported.mems(imports),
              globals = imported.globals(imports),
              importedGlobals = imported.globals(imports),
              tags = imported.tags(imports))
            (sec.id, tpes, imports, codes, tags, ctx1)
          }
    }

    override val tagTraverse = {
      case ((idx, tpes, imports, codes, _, ctx), sec@Section.Tags(tags)) =>
        for (_ <- validateAll(tags, ctx, validateTag))
          yield {
            (sec.id, tpes, imports, codes, tags, ctx.copy[F](tags = ctx.tags ++ tags))
          }
    }

    override val functionsTraverse = {
      case ((idx, _, imports, codes, tags, ctx), sec@Section.Functions(tpes)) =>
        F.pure {
          val funcs = tpes.map(ctx.types(_))
          (sec.id, tpes, imports, codes, tags, ctx.copy[F](funcs = ctx.funcs ++ funcs))
        }
    }

    override val tablesTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Tables(tables)) =>
        for (_ <- validateAll(tables, validateTableType))
          yield (sec.id, tpes, imports, codes, tags, ctx.copy[F](tables = ctx.tables ++ tables))
    }

    override val elementsTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Elements(elems)) =>
        for (_ <- validateAll(elems, ctx, validateElem))
          yield (sec.id, tpes, imports, codes, tags, ctx.copy[F](elems = ctx.elems ++ elems))
    }

    override val memoriesTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Memories(mems)) =>
        if (ctx.mems.size + mems.size > 1)
          F.raiseError[Acc](new ValidationException("at most one memory is allowed."))
        else
          for (_ <- validateAll(mems, validateMemType))
            yield (sec.id, tpes, imports, codes, tags, ctx.copy[F](mems = ctx.mems ++ mems))
    }

    override val datasTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Datas(datas)) =>
        for (_ <- validateAll(datas, ctx, validateData))
          yield (sec.id, tpes, imports, codes, tags, ctx.copy[F](datas = ctx.datas ++ datas))
    }

    override val globalsTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Globals(globals)) =>
        for (_ <- validateAll(globals, ctx.copy[F](globals = imported.globals(imports)), validateGlobal))
          yield (sec.id, tpes, imports, codes, tags, ctx.copy[F](globals = ctx.globals ++ globals.map(_.tpe)))
    }

    override val exportsTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Exports(exports)) =>
        val duplicate = exports
          .groupBy(_.fieldName)
          .view
          .mapValues(_.size)
          .find(_._2 > 1)
        duplicate match {
          case Some((name, _)) =>
            F.raiseError[Acc](new ValidationException(s"duplicate export name $name."))
          case None =>
            for (_ <- validateAll(exports, ctx, validateExport))
              yield (sec.id, tpes, imports, codes, tags, ctx)
        }
    }

    override val startTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Start(start)) =>
        for (_ <- validateStart(start, ctx))
          yield (sec.id, tpes, imports, codes, tags, ctx)
    }

    override val codeTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.Code(code)) =>
        if (code.size != tpes.size)
          F.raiseError[Acc](
            new ValidationException("code and function sections must have the same number of elements")
          )
        else {
          var idx = 0
          val funcs = code.zip(tpes).map {
            case (FuncBody(locals, code), typeIdx) =>
              val locs = locals.flatMap {
                case LocalEntry(count, tpe) =>
                  Vector.fill(count)(tpe)
              }
              val f = Func(idx, typeIdx, locs, code)
              idx += 1
              f
          }
          for (_ <- validateAll(funcs, ctx, validateFunction))
            yield (sec.id, tpes, imports, code.size, tags, ctx)
        }
    }

    override val dataCountTraverse = {
      case ((idx, tpes, imports, codes, tags, ctx), sec@Section.DataCount(count)) =>
        if (ctx.datas.size != count)
          F.raiseError[Acc](new ValidationException(s"data count mismatch: expected $count, found ${ctx.datas.size}."))
        else
          F.pure((sec.id, tpes, imports, codes, tags, ctx.copy[F](dataCount = Some(count))))
    }



  }

  def validate(stream: Stream[F, Section]): Stream[F, Section] =
    // emit a `None` at the end to allow us to perform last checks
    stream.noneTerminate
      .evalMapAccumulate((0, Vector.empty[Int], Vector.empty[Import], 0, Vector.empty[TagType], EmptyContext[F])) {
        case (acc@(idx, _, _, _, _, _), Some(sec)) =>

          /** This check has broken with WASM2, where the sec.id does no longer match the order of evaluation required.
           * Currently, this order is implicitly supplied in the `Resolver` for text parsing, end explicitly in the ModuleLoader for binary parsing.
           * However, this check might need to be reimplemented if the order of sections is not guaranteed.
           *
           * if (sec.id > 0 && sec.id <= idx)
           * F.raiseError[(Acc, Option[Section])](
           * new ValidationException(s"${nameOf(sec.id)} section may not appear after ${nameOf(idx)} section")
           * )
           * else
           * */
          straverser.traverse(acc, sec).map(_ -> sec.some)
        case (acc@(_, tpes, _, codes, _, _), None) =>
          if (tpes.size != codes)
            F.raiseError[(Acc, Option[Section])](
              new ValidationException("code and function sections must have the same number of elements"))
          else
            F.pure((acc, Option.empty[Section]))
      }
      .map(_._2)
      .unNoneTerminate

  def getExpr(m: Seq[Inst]): Expr =
    m match {
      case Seq(inst) => Vector(inst)
      case _ => Vector.empty
    }

  private def nameOf(id: Int) =
    id match {
      case 0 => "custom"
      case 1 => "type"
      case 2 => "import"
      case 3 => "function"
      case 4 => "table"
      case 5 => "memory"
      case 6 => "global"
      case 7 => "export"
      case 8 => "start"
      case 9 => "element"
      case 10 => "code"
      case 11 => "data"
      case 13 => "tag"
      case _ => "unknown"
    }

}
