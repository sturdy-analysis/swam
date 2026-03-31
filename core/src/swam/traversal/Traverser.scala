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
package traversal

import syntax._

import cats._
import cats.implicits._

/** Traverses a WebAssembly program and computes some result.
  * Tree traversal is performed in bottom-up order, with a _preparation_ phase
  * for recursive instructions to upgrade the context before inspecting children.
  *
  * Every instruction has a default noop `traverse` method, as well as a instruction categories
  * (see group `Category` for [[swam.syntax.Inst instructions]]).
  *
  * To implement your own traversal, you can override the methods that need specific handling.
  *
  */
class Traverser[F[_], Res](implicit F: Monad[F]) {

  protected[this] val fst = (res: Res, i: Inst) => F.pure(res)

  val constTraverse: (Res, AConst) => F[Res] = {
    case (res, c @ i32.Const(_)) => i32ConstTraverse(res, c)
    case (res, c @ i64.Const(_)) => i64ConstTraverse(res, c)
    case (res, c @ f32.Const(_)) => f32ConstTraverse(res, c)
    case (res, c @ f64.Const(_)) => f64ConstTraverse(res, c)
  }
  val unopTraverse: (Res, Unop) => F[Res] = {
    case (res, i32.Clz)       => i32ClzTraverse(res, i32.Clz)
    case (res, i32.Ctz)       => i32CtzTraverse(res, i32.Ctz)
    case (res, i32.Popcnt)    => i32PopcntTraverse(res, i32.Popcnt)
    case (res, i32.Extend8S)  => i32Extend8STraverse(res, i32.Extend8S)
    case (res, i32.Extend16S) => i32Extend16STraverse(res, i32.Extend16S)
    case (res, i64.Clz)       => i64ClzTraverse(res, i64.Clz)
    case (res, i64.Ctz)       => i64CtzTraverse(res, i64.Ctz)
    case (res, i64.Popcnt)    => i64PopcntTraverse(res, i64.Popcnt)
    case (res, i64.Extend8S)  => i64Extend8STraverse(res, i64.Extend8S)
    case (res, i64.Extend16S) => i64Extend16STraverse(res, i64.Extend16S)
    case (res, i64.Extend32S) => i64Extend32STraverse(res, i64.Extend32S)
    case (res, f32.Abs)       => f32AbsTraverse(res, f32.Abs)
    case (res, f32.Neg)       => f32NegTraverse(res, f32.Neg)
    case (res, f32.Sqrt)      => f32SqrtTraverse(res, f32.Sqrt)
    case (res, f32.Ceil)      => f32CeilTraverse(res, f32.Ceil)
    case (res, f32.Floor)     => f32FloorTraverse(res, f32.Floor)
    case (res, f32.Trunc)     => f32TruncTraverse(res, f32.Trunc)
    case (res, f32.Nearest)   => f32NearestTraverse(res, f32.Nearest)
    case (res, f64.Abs)       => f64AbsTraverse(res, f64.Abs)
    case (res, f64.Neg)       => f64NegTraverse(res, f64.Neg)
    case (res, f64.Sqrt)      => f64SqrtTraverse(res, f64.Sqrt)
    case (res, f64.Ceil)      => f64CeilTraverse(res, f64.Ceil)
    case (res, f64.Floor)     => f64FloorTraverse(res, f64.Floor)
    case (res, f64.Trunc)     => f64TruncTraverse(res, f64.Trunc)
    case (res, f64.Nearest)   => f64NearestTraverse(res, f64.Nearest)
  }
  val vectorVUnopTraverse: (Res, VVectorUnop) => F[Res] = {
    case (res, v128.Not)      => v128NotTraverse(res, v128.Not)
  }
  val vectorUnopTraverse: (Res, VectorUnop) => F[Res] = {
    case (res, i8x16.Abs)     => i8x16AbsTraverse(res, i8x16.Abs)
    case (res, i8x16.Neg)     => i8x16NegTraverse(res, i8x16.Neg)
    case (res, i16x8.Abs)     => i16x8AbsTraverse(res, i16x8.Abs)
    case (res, i16x8.Neg)     => i16x8NegTraverse(res, i16x8.Neg)
    case (res, i32x4.Abs)     => i32x4AbsTraverse(res, i32x4.Abs)
    case (res, i32x4.Neg)     => i32x4NegTraverse(res, i32x4.Neg)
    case (res, i64x2.Abs)     => i64x2AbsTraverse(res, i64x2.Abs)
    case (res, i64x2.Neg)     => i64x2NegTraverse(res, i64x2.Neg)

    case (res, f32x4.Abs)     => f32x4AbsTraverse(res, f32x4.Abs)
    case (res, f32x4.Neg)     => f32x4NegTraverse(res, f32x4.Neg)
    case (res, f32x4.Sqrt)    => f32x4SqrtTraverse(res, f32x4.Sqrt)
    case (res, f32x4.Ceil)    => f32x4CeilTraverse(res, f32x4.Ceil)
    case (res, f32x4.Floor)   => f32x4FloorTraverse(res, f32x4.Floor)
    case (res, f32x4.Trunc)   => f32x4TruncTraverse(res, f32x4.Trunc)
    case (res, f32x4.Nearest) => f32x4NearestTraverse(res, f32x4.Nearest)
    case (res, f64x2.Abs)     => f64x2AbsTraverse(res, f64x2.Abs)
    case (res, f64x2.Neg)     => f64x2NegTraverse(res, f64x2.Neg)
    case (res, f64x2.Sqrt)    => f64x2SqrtTraverse(res, f64x2.Sqrt)
    case (res, f64x2.Ceil)    => f64x2CeilTraverse(res, f64x2.Ceil)
    case (res, f64x2.Floor)   => f64x2FloorTraverse(res, f64x2.Floor)
    case (res, f64x2.Trunc)   => f64x2TruncTraverse(res, f64x2.Trunc)
    case (res, f64x2.Nearest) => f64x2NearestTraverse(res, f64x2.Nearest)

    case (res, i8x16.Popcnt) => i8x16PopcntTraverse(res, i8x16.Popcnt)

    case (res, i16x8.ExtaddPairwiseI8x16S) => i16x8ExtaddPairwiseI8x16STraverse(res, i16x8.ExtaddPairwiseI8x16S)
    case (res, i16x8.ExtaddPairwiseI8x16U) => i16x8ExtaddPairwiseI8x16UTraverse(res, i16x8.ExtaddPairwiseI8x16U)
    case (res, i32x4.ExtaddPairwiseI16x8S) => i32x4ExtaddPairwiseI16x8STraverse(res, i32x4.ExtaddPairwiseI16x8S)
    case (res, i32x4.ExtaddPairwiseI16x8U) => i32x4ExtaddPairwiseI16x8UTraverse(res, i32x4.ExtaddPairwiseI16x8U)
  }

  val binopTraverse: (Res, Binop) => F[Res] = {
    case (res, i32.Add)      => i32AddTraverse(res, i32.Add)
    case (res, i32.Sub)      => i32SubTraverse(res, i32.Sub)
    case (res, i32.Mul)      => i32MulTraverse(res, i32.Mul)
    case (res, i32.DivS)     => i32DivSTraverse(res, i32.DivS)
    case (res, i32.DivU)     => i32DivUTraverse(res, i32.DivU)
    case (res, i32.RemS)     => i32RemSTraverse(res, i32.RemS)
    case (res, i32.RemU)     => i32RemUTraverse(res, i32.RemU)
    case (res, i32.And)      => i32AndTraverse(res, i32.And)
    case (res, i32.Or)       => i32OrTraverse(res, i32.Or)
    case (res, i32.Xor)      => i32XorTraverse(res, i32.Xor)
    case (res, i32.Shl)      => i32ShlTraverse(res, i32.Shl)
    case (res, i32.ShrS)     => i32ShrSTraverse(res, i32.ShrS)
    case (res, i32.ShrU)     => i32ShrUTraverse(res, i32.ShrU)
    case (res, i32.Rotl)     => i32RotlTraverse(res, i32.Rotl)
    case (res, i32.Rotr)     => i32RotrTraverse(res, i32.Rotr)
    case (res, i64.Add)      => i64AddTraverse(res, i64.Add)
    case (res, i64.Sub)      => i64SubTraverse(res, i64.Sub)
    case (res, i64.Mul)      => i64MulTraverse(res, i64.Mul)
    case (res, i64.DivS)     => i64DivSTraverse(res, i64.DivS)
    case (res, i64.DivU)     => i64DivUTraverse(res, i64.DivU)
    case (res, i64.RemS)     => i64RemSTraverse(res, i64.RemS)
    case (res, i64.RemU)     => i64RemUTraverse(res, i64.RemU)
    case (res, i64.And)      => i64AndTraverse(res, i64.And)
    case (res, i64.Or)       => i64OrTraverse(res, i64.Or)
    case (res, i64.Xor)      => i64XorTraverse(res, i64.Xor)
    case (res, i64.Shl)      => i64ShlTraverse(res, i64.Shl)
    case (res, i64.ShrS)     => i64ShrSTraverse(res, i64.ShrS)
    case (res, i64.ShrU)     => i64ShrUTraverse(res, i64.ShrU)
    case (res, i64.Rotl)     => i64RotlTraverse(res, i64.Rotl)
    case (res, i64.Rotr)     => i64RotrTraverse(res, i64.Rotr)
    case (res, f32.Add)      => f32AddTraverse(res, f32.Add)
    case (res, f32.Sub)      => f32SubTraverse(res, f32.Sub)
    case (res, f32.Mul)      => f32MulTraverse(res, f32.Mul)
    case (res, f32.Div)      => f32DivTraverse(res, f32.Div)
    case (res, f32.Min)      => f32MinTraverse(res, f32.Min)
    case (res, f32.Max)      => f32MaxTraverse(res, f32.Max)
    case (res, f32.Copysign) => f32CopysignTraverse(res, f32.Copysign)
    case (res, f64.Add)      => f64AddTraverse(res, f64.Add)
    case (res, f64.Sub)      => f64SubTraverse(res, f64.Sub)
    case (res, f64.Mul)      => f64MulTraverse(res, f64.Mul)
    case (res, f64.Div)      => f64DivTraverse(res, f64.Div)
    case (res, f64.Min)      => f64MinTraverse(res, f64.Min)
    case (res, f64.Max)      => f64MaxTraverse(res, f64.Max)
    case (res, f64.Copysign) => f64CopysignTraverse(res, f64.Copysign)
  }
  val vectorVBinopTraverse: (Res, VVectorBinop) => F[Res] = {
    case (res, v128.And)      => v128AndTraverse(res, v128.And)
    case (res, v128.AndNot)   => v128AndNotTraverse(res, v128.AndNot)
    case (res, v128.Or)       => v128OrTraverse(res, v128.Or)
    case (res, v128.Xor)      => v128XorTraverse(res, v128.Xor)
  }
  val vectorBinopTraverse: (Res, VectorBinop) => F[Res] = {
    case (res, i8x16.Add)     => i8x16AddTraverse(res, i8x16.Add)
    case (res, i8x16.Sub)     => i8x16SubTraverse(res, i8x16.Sub)
    case (res, i8x16.MinS)    => i8x16MinSTraverse(res, i8x16.MinS)
    case (res, i8x16.MaxS)    => i8x16MaxSTraverse(res, i8x16.MaxS)
    case (res, i8x16.MinU)    => i8x16MinUTraverse(res, i8x16.MinU)
    case (res, i8x16.MaxU)    => i8x16MaxUTraverse(res, i8x16.MaxU)
    case (res, i8x16.AddSatS) => i8x16AddSatSTraverse(res, i8x16.AddSatS)
    case (res, i8x16.AddSatU) => i8x16AddSatUTraverse(res, i8x16.AddSatU)
    case (res, i8x16.SubSatS) => i8x16SubSatSTraverse(res, i8x16.SubSatS)
    case (res, i8x16.SubSatU) => i8x16SubSatUTraverse(res, i8x16.SubSatU)
    case (res, i8x16.AvgrU)   => i8x16AvgrUTraverse(res, i8x16.AvgrU)

    case (res, i16x8.Add)     => i16x8AddTraverse(res, i16x8.Add)
    case (res, i16x8.Sub)     => i16x8SubTraverse(res, i16x8.Sub)
    case (res, i16x8.Mul)     => i16x8MulTraverse(res, i16x8.Mul)
    case (res, i16x8.MinS)    => i16x8MinSTraverse(res, i16x8.MinS)
    case (res, i16x8.MaxS)    => i16x8MaxSTraverse(res, i16x8.MaxS)
    case (res, i16x8.MinU)    => i16x8MinUTraverse(res, i16x8.MinU)
    case (res, i16x8.MaxU)    => i16x8MaxUTraverse(res, i16x8.MaxU)
    case (res, i16x8.AddSatS) => i16x8AddSatSTraverse(res, i16x8.AddSatS)
    case (res, i16x8.AddSatU) => i16x8AddSatUTraverse(res, i16x8.AddSatU)
    case (res, i16x8.SubSatS) => i16x8SubSatSTraverse(res, i16x8.SubSatS)
    case (res, i16x8.SubSatU) => i16x8SubSatUTraverse(res, i16x8.SubSatU)
    case (res, i16x8.AvgrU)   => i16x8AvgrUTraverse(res, i16x8.AvgrU)
    case (res, i16x8.Q15MulrSatS) => i16x8Q15MulrSatSTraverse(res, i16x8.Q15MulrSatS)

    case (res, i32x4.Add)     => i32x4AddTraverse(res, i32x4.Add)
    case (res, i32x4.Sub)     => i32x4SubTraverse(res, i32x4.Sub)
    case (res, i32x4.Mul)     => i32x4MulTraverse(res, i32x4.Mul)
    case (res, i32x4.MinS)    => i32x4MinSTraverse(res, i32x4.MinS)
    case (res, i32x4.MaxS)    => i32x4MaxSTraverse(res, i32x4.MaxS)
    case (res, i32x4.MinU)    => i32x4MinUTraverse(res, i32x4.MinU)
    case (res, i32x4.MaxU)    => i32x4MaxUTraverse(res, i32x4.MaxU)

    case (res, i64x2.Add)     => i64x2AddTraverse(res, i64x2.Add)
    case (res, i64x2.Sub)     => i64x2SubTraverse(res, i64x2.Sub)
    case (res, i64x2.Mul)     => i64x2MulTraverse(res, i64x2.Mul)

    case (res, f32x4.Add)     => f32x4AddTraverse(res, f32x4.Add)
    case (res, f32x4.Sub)     => f32x4SubTraverse(res, f32x4.Sub)
    case (res, f32x4.Mul)     => f32x4MulTraverse(res, f32x4.Mul)
    case (res, f32x4.Div)     => f32x4DivTraverse(res, f32x4.Div)
    case (res, f32x4.Min)     => f32x4MinTraverse(res, f32x4.Min)
    case (res, f32x4.Max)     => f32x4MaxTraverse(res, f32x4.Max)
    case (res, f32x4.PMin)    => f32x4PMinTraverse(res, f32x4.PMin)
    case (res, f32x4.PMax)    => f32x4PMaxTraverse(res, f32x4.PMax)

    case (res, f64x2.Add)     => f64x2AddTraverse(res, f64x2.Add)
    case (res, f64x2.Sub)     => f64x2SubTraverse(res, f64x2.Sub)
    case (res, f64x2.Mul)     => f64x2MulTraverse(res, f64x2.Mul)
    case (res, f64x2.Div)     => f64x2DivTraverse(res, f64x2.Div)
    case (res, f64x2.Min)     => f64x2MinTraverse(res, f64x2.Min)
    case (res, f64x2.Max)     => f64x2MaxTraverse(res, f64x2.Max)
    case (res, f64x2.PMin)    => f64x2PMinTraverse(res, f64x2.PMin)
    case (res, f64x2.PMax)    => f64x2PMaxTraverse(res, f64x2.PMax)

    case (res, i32x4.DotI16x8S) => i32x4DotI16x8STraverse(res, i32x4.DotI16x8S)

    case (res, i16x8.ExtmulLowI8x16S)    => i16x8ExtmulLowI8x16STraverse(res, i16x8.ExtmulLowI8x16S)
    case (res, i16x8.ExtmulHighI8x16S)   => i16x8ExtmulHighI8x16STraverse(res, i16x8.ExtmulHighI8x16S)
    case (res, i16x8.ExtmulLowI8x16U)    => i16x8ExtmulLowI8x16UTraverse(res, i16x8.ExtmulLowI8x16U)
    case (res, i16x8.ExtmulHighI8x16U)   => i16x8ExtmulHighI8x16UTraverse(res, i16x8.ExtmulHighI8x16U)
    case (res, i32x4.ExtmulLowI16x8S)    => i32x4ExtmulLowI16x8STraverse(res, i32x4.ExtmulLowI16x8S)
    case (res, i32x4.ExtmulHighI16x8S)   => i32x4ExtmulHighI16x8STraverse(res, i32x4.ExtmulHighI16x8S)
    case (res, i32x4.ExtmulLowI16x8U)    => i32x4ExtmulLowI16x8UTraverse(res, i32x4.ExtmulLowI16x8U)
    case (res, i32x4.ExtmulHighI16x8U)   => i32x4ExtmulHighI16x8UTraverse(res, i32x4.ExtmulHighI16x8U)
    case (res, i64x2.ExtmulLowI32x4S)    => i64x2ExtmulLowI32x4STraverse(res, i64x2.ExtmulLowI32x4S)
    case (res, i64x2.ExtmulHighI32x4S)   => i64x2ExtmulHighI32x4STraverse(res, i64x2.ExtmulHighI32x4S)
    case (res, i64x2.ExtmulLowI32x4U)    => i64x2ExtmulLowI32x4UTraverse(res, i64x2.ExtmulLowI32x4U)
    case (res, i64x2.ExtmulHighI32x4U)   => i64x2ExtmulHighI32x4UTraverse(res, i64x2.ExtmulHighI32x4U)
  }

  val vectorVTernopTraverse: (Res, VVectorTernop) => F[Res] = {
    case (res, v128.BitSelect) => v128BitSelectTraverse(res, v128.BitSelect)
  }
  val testopTraverse: (Res, Testop) => F[Res] = {
    case (res, i32.Eqz) => i32EqzTraverse(res, i32.Eqz)
    case (res, i64.Eqz) => i64EqzTraverse(res, i64.Eqz)
  }
  val vectorVTestopTraverse: (Res, VVectorTestop) => F[Res] = {
    case (res, v128.AnyTrue) => v128AnyTrueTraverse(res, v128.AnyTrue)
  }
  val vectorTestopTraverse: (Res, VectorTestop) => F[Res] = {
    case (res, i8x16.AllTrue) => i8x16AllTrueTraverse(res, i8x16.AllTrue)
    case (res, i16x8.AllTrue) => i16x8AllTrueTraverse(res, i16x8.AllTrue)
    case (res, i32x4.AllTrue) => i32x4AllTrueTraverse(res, i32x4.AllTrue)
    case (res, i64x2.AllTrue) => i64x2AllTrueTraverse(res, i64x2.AllTrue)
  }
  val vectorSplatTraverse: (Res, VectorSplat) => F[Res] = {
    case (res, i8x16.Splat) => i8x16SplatTraverse(res, i8x16.Splat)
    case (res, i16x8.Splat) => i16x8SplatTraverse(res, i16x8.Splat)
    case (res, i32x4.Splat) => i32x4SplatTraverse(res, i32x4.Splat)
    case (res, i64x2.Splat) => i64x2SplatTraverse(res, i64x2.Splat)
    case (res, f32x4.Splat) => f32x4SplatTraverse(res, f32x4.Splat)
    case (res, f64x2.Splat) => f64x2SplatTraverse(res, f64x2.Splat)
  }
  val vectorExtractLaneTraverse: (Res, VectorExtractLane) => F[Res] = {
    case (res, i8x16.ExtractLaneS(lane)) => i8x16ExtractLaneSTraverse(res, i8x16.ExtractLaneS(lane))
    case (res, i8x16.ExtractLaneU(lane)) => i8x16ExtractLaneUTraverse(res, i8x16.ExtractLaneU(lane))
    case (res, i16x8.ExtractLaneS(lane)) => i16x8ExtractLaneSTraverse(res, i16x8.ExtractLaneS(lane))
    case (res, i16x8.ExtractLaneU(lane)) => i16x8ExtractLaneUTraverse(res, i16x8.ExtractLaneU(lane))
    case (res, i32x4.ExtractLane(lane)) => i32x4ExtractLaneTraverse(res, i32x4.ExtractLane(lane))
    case (res, i64x2.ExtractLane(lane)) => i64x2ExtractLaneTraverse(res, i64x2.ExtractLane(lane))
    case (res, f32x4.ExtractLane(lane)) => f32x4ExtractLaneTraverse(res, f32x4.ExtractLane(lane))
    case (res, f64x2.ExtractLane(lane)) => f64x2ExtractLaneTraverse(res, f64x2.ExtractLane(lane))
  }
  val vectorReplaceLaneTraverse: (Res, VectorReplaceLane) => F[Res] = {
    case (res, i8x16.ReplaceLane(lane)) => i8x16ReplaceLaneTraverse(res, i8x16.ReplaceLane(lane))
    case (res, i16x8.ReplaceLane(lane)) => i16x8ReplaceLaneTraverse(res, i16x8.ReplaceLane(lane))
    case (res, i32x4.ReplaceLane(lane)) => i32x4ReplaceLaneTraverse(res, i32x4.ReplaceLane(lane))
    case (res, i64x2.ReplaceLane(lane)) => i64x2ReplaceLaneTraverse(res, i64x2.ReplaceLane(lane))
    case (res, f32x4.ReplaceLane(lane)) => f32x4ReplaceLaneTraverse(res, f32x4.ReplaceLane(lane))
    case (res, f64x2.ReplaceLane(lane)) => f64x2ReplaceLaneTraverse(res, f64x2.ReplaceLane(lane))
  }
  val vectorShiftopTraverse: (Res, VectorShiftop) => F[Res] = {
    case (res, i8x16.Shl)    => i8x16ShlTraverse(res, i8x16.Shl)
    case (res, i8x16.ShrS)   => i8x16ShrSTraverse(res, i8x16.ShrS)
    case (res, i8x16.ShrU)   => i8x16ShrUTraverse(res, i8x16.ShrU)

    case (res, i16x8.Shl)    => i16x8ShlTraverse(res, i16x8.Shl)
    case (res, i16x8.ShrS)   => i16x8ShrSTraverse(res, i16x8.ShrS)
    case (res, i16x8.ShrU)   => i16x8ShrUTraverse(res, i16x8.ShrU)

    case (res, i32x4.Shl)    => i32x4ShlTraverse(res, i32x4.Shl)
    case (res, i32x4.ShrS)   => i32x4ShrSTraverse(res, i32x4.ShrS)
    case (res, i32x4.ShrU)   => i32x4ShrUTraverse(res, i32x4.ShrU)

    case (res, i64x2.Shl)    => i64x2ShlTraverse(res, i64x2.Shl)
    case (res, i64x2.ShrS)   => i64x2ShrSTraverse(res, i64x2.ShrS)
    case (res, i64x2.ShrU)   => i64x2ShrUTraverse(res, i64x2.ShrU)
  }
  val vectorNarrowTraverse: (Res, VectorNarrow) => F[Res] = {
    case (res, i8x16.NarrowI16x8S) => i8x16NarrowI16x8STraverse(res, i8x16.NarrowI16x8S)
    case (res, i8x16.NarrowI16x8U) => i8x16NarrowI16x8UTraverse(res, i8x16.NarrowI16x8U)
    case (res, i16x8.NarrowI32x4S) => i16x8NarrowI32x4STraverse(res, i16x8.NarrowI32x4S)
    case (res, i16x8.NarrowI32x4U) => i16x8NarrowI32x4UTraverse(res, i16x8.NarrowI32x4U)
  }
  val vectorBitmaskTraverse: (Res, VectorBitmask) => F[Res] = {
    case (res, i8x16.Bitmask) => i8x16BitmaskTraverse(res, i8x16.Bitmask)
    case (res, i16x8.Bitmask) => i16x8BitmaskTraverse(res, i16x8.Bitmask)
    case (res, i32x4.Bitmask) => i32x4BitmaskTraverse(res, i32x4.Bitmask)
    case (res, i64x2.Bitmask) => i64x2BitmaskTraverse(res, i64x2.Bitmask)
  }
  val convertopTraverse: (Res, Convertop) => F[Res] = {
    case (res, i32.WrapI64)        => i32WrapI64Traverse(res, i32.WrapI64)
    case (res, i32.TruncSF32)      => i32TruncSF32Traverse(res, i32.TruncSF32)
    case (res, i32.TruncUF32)      => i32TruncUF32Traverse(res, i32.TruncUF32)
    case (res, i32.TruncSF64)      => i32TruncSF64Traverse(res, i32.TruncSF64)
    case (res, i32.TruncUF64)      => i32TruncUF64Traverse(res, i32.TruncUF64)
    case (res, i32.ReinterpretF32) => i32ReinterpretF32Traverse(res, i32.ReinterpretF32)
    case (res, i64.ExtendSI32)     => i64ExtendSI32Traverse(res, i64.ExtendSI32)
    case (res, i64.ExtendUI32)     => i64ExtendUI32Traverse(res, i64.ExtendUI32)
    case (res, i64.TruncSF32)      => i64TruncSF32Traverse(res, i64.TruncSF32)
    case (res, i64.TruncUF32)      => i64TruncUF32Traverse(res, i64.TruncUF32)
    case (res, i64.TruncSF64)      => i64TruncSF64Traverse(res, i64.TruncSF64)
    case (res, i64.TruncUF64)      => i64TruncUF64Traverse(res, i64.TruncUF64)
    case (res, i64.ReinterpretF64) => i64ReinterpretF64Traverse(res, i64.ReinterpretF64)
    case (res, f32.DemoteF64)      => f32DemoteF64Traverse(res, f32.DemoteF64)
    case (res, f32.ConvertSI32)    => f32ConvertSI32Traverse(res, f32.ConvertSI32)
    case (res, f32.ConvertUI32)    => f32ConvertUI32Traverse(res, f32.ConvertUI32)
    case (res, f32.ConvertSI64)    => f32ConvertSI64Traverse(res, f32.ConvertSI64)
    case (res, f32.ConvertUI64)    => f32ConvertUI64Traverse(res, f32.ConvertUI64)
    case (res, f32.ReinterpretI32) => f32ReinterpretI32Traverse(res, f32.ReinterpretI32)
    case (res, f64.PromoteF32)     => f64PromoteF32Traverse(res, f64.PromoteF32)
    case (res, f64.ConvertSI32)    => f64ConvertSI32Traverse(res, f64.ConvertSI32)
    case (res, f64.ConvertUI32)    => f64ConvertUI32Traverse(res, f64.ConvertUI32)
    case (res, f64.ConvertSI64)    => f64ConvertSI64Traverse(res, f64.ConvertSI64)
    case (res, f64.ConvertUI64)    => f64ConvertUI64Traverse(res, f64.ConvertUI64)
    case (res, f64.ReinterpretI64) => f64ReinterpretI64Traverse(res, f64.ReinterpretI64)
  }
  val vectorConvertopTraverse: (Res, VectorConvertop) => F[Res] = {
    case (res, i16x8.ExtendLowI8x16S)   => i16x8ExtendLowI8x16STraverse(res, i16x8.ExtendLowI8x16S)
    case (res, i16x8.ExtendHighI8x16S)  => i16x8ExtendHighI8x16STraverse(res, i16x8.ExtendHighI8x16S)
    case (res, i16x8.ExtendLowI8x16U)   => i16x8ExtendLowI8x16UTraverse(res, i16x8.ExtendLowI8x16U)
    case (res, i16x8.ExtendHighI8x16U)  => i16x8ExtendHighI8x16UTraverse(res, i16x8.ExtendHighI8x16U)
    case (res, i32x4.ExtendLowI16x8S)   => i32x4ExtendLowI16x8STraverse(res, i32x4.ExtendLowI16x8S)
    case (res, i32x4.ExtendHighI16x8S)  => i32x4ExtendHighI16x8STraverse(res, i32x4.ExtendHighI16x8S)
    case (res, i32x4.ExtendLowI16x8U)   => i32x4ExtendLowI16x8UTraverse(res, i32x4.ExtendLowI16x8U)
    case (res, i32x4.ExtendHighI16x8U)  => i32x4ExtendHighI16x8UTraverse(res, i32x4.ExtendHighI16x8U)
    case (res, i32x4.TruncSatF32x4S)    => i32x4TruncSatF32x4STraverse(res, i32x4.TruncSatF32x4S)
    case (res, i32x4.TruncSatF32x4U)    => i32x4TruncSatF32x4UTraverse(res, i32x4.TruncSatF32x4U)
    case (res, i32x4.TruncSatF64x2SZero) => i32x4TruncSatF64x2SZeroTraverse(res, i32x4.TruncSatF64x2SZero)
    case (res, i32x4.TruncSatF64x2UZero) => i32x4TruncSatF64x2UZeroTraverse(res, i32x4.TruncSatF64x2UZero)
    case (res, i64x2.ExtendLowI32x4S)   => i64x2ExtendLowI32x4STraverse(res, i64x2.ExtendLowI32x4S)
    case (res, i64x2.ExtendHighI32x4S)  => i64x2ExtendHighI32x4STraverse(res, i64x2.ExtendHighI32x4S)
    case (res, i64x2.ExtendLowI32x4U)   => i64x2ExtendLowI32x4UTraverse(res, i64x2.ExtendLowI32x4U)
    case (res, i64x2.ExtendHighI32x4U)  => i64x2ExtendHighI32x4UTraverse(res, i64x2.ExtendHighI32x4U)
    case (res, f32x4.ConvertI32x4S)     => f32x4ConvertI32x4STraverse(res, f32x4.ConvertI32x4S)
    case (res, f32x4.ConvertI32x4U)     => f32x4ConvertI32x4UTraverse(res, f32x4.ConvertI32x4U)
    case (res, f32x4.DemoteF64x2Zero)   => f32x4DemoteF64x2ZeroTraverse(res, f32x4.DemoteF64x2Zero)
    case (res, f64x2.ConvertLowI32x4S)  => f64x2ConvertLowI32x4STraverse(res, f64x2.ConvertLowI32x4S)
    case (res, f64x2.ConvertLowI32x4U)  => f64x2ConvertLowI32x4UTraverse(res, f64x2.ConvertLowI32x4U)
    case (res, f64x2.PromoteLowF32x4)   => f64x2PromoteLowF32x4Traverse(res, f64x2.PromoteLowF32x4)
  }
  val satConvertopTraverse: (Res, SatConvertop) => F[Res] = {
    case (res, i32.TruncSatSF32) => i32TruncSatSF32Traverse(res, i32.TruncSatSF32)
    case (res, i32.TruncSatUF32) => i32TruncSatUF32Traverse(res, i32.TruncSatUF32)
    case (res, i32.TruncSatSF64) => i32TruncSatSF64Traverse(res, i32.TruncSatSF64)
    case (res, i32.TruncSatUF64) => i32TruncSatUF64Traverse(res, i32.TruncSatUF64)
    case (res, i64.TruncSatSF32) => i64TruncSatSF32Traverse(res, i64.TruncSatSF32)
    case (res, i64.TruncSatUF32) => i64TruncSatUF32Traverse(res, i64.TruncSatUF32)
    case (res, i64.TruncSatSF64) => i64TruncSatSF64Traverse(res, i64.TruncSatSF64)
    case (res, i64.TruncSatUF64) => i64TruncSatUF64Traverse(res, i64.TruncSatUF64)
  }
  val memoryInstTraverse: (Res, MemoryInst) => F[Res] = {
    case (res, m @ Load(_, _, _))      => loadInstTraverse(res, m)
    case (res, m @ LoadN(_, _, _, _))  => loadNInstTraverse(res, m)
    case (res, m @ Store(_, _, _))     => storeInstTraverse(res, m)
    case (res, m @ StoreN(_, _, _, _)) => storeNInstTraverse(res, m)
  }
  val vectorInstTraverse: (Res, VectorInst) => F[Res] = {
    case (res, v @ v128.Const(_))           => v128ConstTraverse(res, v)
    case (res, v @ VVectorUnop(_))          => vectorVUnopTraverse(res, v)
    case (res, v @ VVectorBinop(_))         => vectorVBinopTraverse(res, v)
    case (res, v @ VVectorTernop(_))        => vectorVTernopTraverse(res, v)
    case (res, v @ VVectorTestop(_))        => vectorVTestopTraverse(res, v)
    case (res, v @ i8x16.Swizzle)           => i8x16SwizzleTraverse(res, i8x16.Swizzle)
    case (res, v @ i8x16.Shuffle(_))        => i8x16ShuffleTraverse(res, v)
    case (res, v @ VectorSplat(_))          => vectorSplatTraverse(res, v)
    case (res, v @ VectorExtractLane(_))    => vectorExtractLaneTraverse(res, v)
    case (res, v @ VectorReplaceLane(_))    => vectorReplaceLaneTraverse(res, v)
    case (res, v @ VectorUnop(_))           => vectorUnopTraverse(res, v)
    case (res, v @ VectorBinop(_))          => vectorBinopTraverse(res, v)
    case (res, v @ VectorRelop(_))          => vectorRelopTraverse(res, v)
    case (res, v @ VectorShiftop(_))        => vectorShiftopTraverse(res, v)
    case (res, v @ VectorTestop(_))         => vectorTestopTraverse(res, v)
    case (res, v @ VectorNarrow(_))         => vectorNarrowTraverse(res, v)
    case (res, v @ VectorConvertop(_))      => vectorConvertopTraverse(res, v)
    case (res, v @ VectorBitmask(_))        => vectorBitmaskTraverse(res, v)
    case (res, v @ v128.Load(_, _))         => v128LoadTraverse(res, v)
    case (res, v @ LoadVector(_))           => vectorLoadNxMInstTraverse(res, v)
    case (res, v @ LoadVectorSplat(_))      => vectorLoadSplatInstTraverse(res, v)
    case (res, v @ LoadVectorZero(_))       => vectorLoadZeroInstTraverse(res, v)
    case (res, v @ LoadVectorLane(_))       => vectorLoadLaneInstTraverse(res, v)
    case (res, v @ StoreVectorLane(_))      => vectorStoreLaneInstTraverse(res, v)
    case (res, v @ v128.Store(_, _))        => v128StoreTraverse(res, v)
    // Relaxed SIMD
    case (res, i8x16.RelaxedSwizzle)                => i8x16RelaxedSwizzleTraverse(res, i8x16.RelaxedSwizzle)
    case (res, i8x16.RelaxedLaneselect)             => i8x16RelaxedLaneselectTraverse(res, i8x16.RelaxedLaneselect)
    case (res, i16x8.RelaxedLaneselect)             => i16x8RelaxedLaneselectTraverse(res, i16x8.RelaxedLaneselect)
    case (res, i16x8.RelaxedQ15MulrS)               => i16x8RelaxedQ15MulrSTraverse(res, i16x8.RelaxedQ15MulrS)
    case (res, i16x8.RelaxedDotI8x16I7x16S)        => i16x8RelaxedDotI8x16I7x16STraverse(res, i16x8.RelaxedDotI8x16I7x16S)
    case (res, i32x4.RelaxedTruncF32x4S)            => i32x4RelaxedTruncF32x4STraverse(res, i32x4.RelaxedTruncF32x4S)
    case (res, i32x4.RelaxedTruncF32x4U)            => i32x4RelaxedTruncF32x4UTraverse(res, i32x4.RelaxedTruncF32x4U)
    case (res, i32x4.RelaxedTruncF64x2SZero)        => i32x4RelaxedTruncF64x2SZeroTraverse(res, i32x4.RelaxedTruncF64x2SZero)
    case (res, i32x4.RelaxedTruncF64x2UZero)        => i32x4RelaxedTruncF64x2UZeroTraverse(res, i32x4.RelaxedTruncF64x2UZero)
    case (res, i32x4.RelaxedLaneselect)             => i32x4RelaxedLaneselectTraverse(res, i32x4.RelaxedLaneselect)
    case (res, i32x4.RelaxedDotI8x16I7x16AddS)     => i32x4RelaxedDotI8x16I7x16AddSTraverse(res, i32x4.RelaxedDotI8x16I7x16AddS)
    case (res, i64x2.RelaxedLaneselect)             => i64x2RelaxedLaneselectTraverse(res, i64x2.RelaxedLaneselect)
    case (res, f32x4.RelaxedMadd)                   => f32x4RelaxedMaddTraverse(res, f32x4.RelaxedMadd)
    case (res, f32x4.RelaxedNmadd)                  => f32x4RelaxedNmaddTraverse(res, f32x4.RelaxedNmadd)
    case (res, f32x4.RelaxedMin)                    => f32x4RelaxedMinTraverse(res, f32x4.RelaxedMin)
    case (res, f32x4.RelaxedMax)                    => f32x4RelaxedMaxTraverse(res, f32x4.RelaxedMax)
    case (res, f64x2.RelaxedMadd)                   => f64x2RelaxedMaddTraverse(res, f64x2.RelaxedMadd)
    case (res, f64x2.RelaxedNmadd)                  => f64x2RelaxedNmaddTraverse(res, f64x2.RelaxedNmadd)
    case (res, f64x2.RelaxedMin)                    => f64x2RelaxedMinTraverse(res, f64x2.RelaxedMin)
    case (res, f64x2.RelaxedMax)                    => f64x2RelaxedMaxTraverse(res, f64x2.RelaxedMax)
  }
  val loadInstTraverse: (Res, LoadInst) => F[Res] = {
    case (res, l @ i32.Load(_, _)) => i32LoadTraverse(res, l)
    case (res, l @ i64.Load(_, _)) => i64LoadTraverse(res, l)
    case (res, l @ f32.Load(_, _)) => f32LoadTraverse(res, l)
    case (res, l @ f64.Load(_, _)) => f64LoadTraverse(res, l)
  }
  val loadNInstTraverse: (Res, LoadNInst) => F[Res] = {
    case (res, l @ i32.Load8S(_, _))  => i32Load8STraverse(res, l)
    case (res, l @ i32.Load8U(_, _))  => i32Load8UTraverse(res, l)
    case (res, l @ i32.Load16S(_, _)) => i32Load16STraverse(res, l)
    case (res, l @ i32.Load16U(_, _)) => i32Load16UTraverse(res, l)
    case (res, l @ i64.Load8S(_, _))  => i64Load8STraverse(res, l)
    case (res, l @ i64.Load8U(_, _))  => i64Load8UTraverse(res, l)
    case (res, l @ i64.Load16S(_, _)) => i64Load16STraverse(res, l)
    case (res, l @ i64.Load16U(_, _)) => i64Load16UTraverse(res, l)
    case (res, l @ i64.Load32S(_, _)) => i64Load32STraverse(res, l)
    case (res, l @ i64.Load32U(_, _)) => i64Load32UTraverse(res, l)
  }
  val vectorLoadNxMInstTraverse: (Res, LoadVector) => F[Res] = {
    case (res, l @ v128.Load8x8S(_, _)) => v128Load8x8STraverse(res, l)
    case (res, l @ v128.Load8x8U(_, _)) => v128Load8x8UTraverse(res, l)
    case (res, l @ v128.Load16x4S(_, _)) => v128Load16x4STraverse(res, l)
    case (res, l @ v128.Load16x4U(_, _)) => v128Load16x4UTraverse(res, l)
    case (res, l @ v128.Load32x2S(_, _)) => v128Load32x2STraverse(res, l)
    case (res, l @ v128.Load32x2U(_, _)) => v128Load32x2UTraverse(res, l)
  }
  val vectorLoadSplatInstTraverse: (Res, LoadVectorSplat) => F[Res] = {
    case (res, l @ v128.Load8Splat(_, _)) => v128Load8SplatTraverse(res, l)
    case (res, l @ v128.Load16Splat(_, _)) => v128Load16SplatTraverse(res, l)
    case (res, l @ v128.Load32Splat(_, _)) => v128Load32SplatTraverse(res, l)
    case (res, l @ v128.Load64Splat(_, _)) => v128Load64SplatTraverse(res, l)
  }
  val vectorLoadZeroInstTraverse: (Res, LoadVectorZero) => F[Res] = {
    case (res, l @ v128.Load32Zero(_, _)) => v128Load32ZeroTraverse(res, l)
    case (res, l @ v128.Load64Zero(_, _)) => v128Load64ZeroTraverse(res, l)
  }
  val vectorLoadLaneInstTraverse: (Res, LoadVectorLane) => F[Res] = {
    case (res, l @ v128.Load8Lane(_, _, _))  => v128Load8LaneTraverse(res, l)
    case (res, l @ v128.Load16Lane(_, _, _)) => v128Load16LaneTraverse(res, l)
    case (res, l @ v128.Load32Lane(_, _, _)) => v128Load32LaneTraverse(res, l)
    case (res, l @ v128.Load64Lane(_, _, _)) => v128Load64LaneTraverse(res, l)
  }
  val storeInstTraverse: (Res, StoreInst) => F[Res] = {
    case (res, l @ i32.Store(_, _)) => i32StoreTraverse(res, l)
    case (res, l @ i64.Store(_, _)) => i64StoreTraverse(res, l)
    case (res, l @ f32.Store(_, _)) => f32StoreTraverse(res, l)
    case (res, l @ f64.Store(_, _)) => f64StoreTraverse(res, l)
  }
  val storeNInstTraverse: (Res, StoreNInst) => F[Res] = {
    case (res, l @ i32.Store8(_, _))  => i32Store8Traverse(res, l)
    case (res, l @ i32.Store16(_, _)) => i32Store16Traverse(res, l)
    case (res, l @ i64.Store8(_, _))  => i64Store8Traverse(res, l)
    case (res, l @ i64.Store16(_, _)) => i64Store16Traverse(res, l)
    case (res, l @ i64.Store32(_, _)) => i64Store32Traverse(res, l)
  }
  val vectorStoreLaneInstTraverse: (Res, StoreVectorLane) => F[Res] = {
    case (res, l @ v128.Store8Lane(_, _, _))  => v128Store8LaneTraverse(res, l)
    case (res, l @ v128.Store16Lane(_, _, _)) => v128Store16LaneTraverse(res, l)
    case (res, l @ v128.Store32Lane(_, _, _)) => v128Store32LaneTraverse(res, l)
    case (res, l @ v128.Store64Lane(_, _, _)) => v128Store64LaneTraverse(res, l)
  }
  val relopTraverse: (Res, Relop) => F[Res] = {
    case (res, i32.Eq)  => i32EqTraverse(res, i32.Eq)
    case (res, i32.Ne)  => i32NeTraverse(res, i32.Ne)
    case (res, i32.LtS) => i32LtSTraverse(res, i32.LtS)
    case (res, i32.LtU) => i32LtUTraverse(res, i32.LtU)
    case (res, i32.GtS) => i32GtSTraverse(res, i32.GtS)
    case (res, i32.GtU) => i32GtUTraverse(res, i32.GtU)
    case (res, i32.LeS) => i32LeSTraverse(res, i32.LeS)
    case (res, i32.LeU) => i32LeUTraverse(res, i32.LeU)
    case (res, i32.GeS) => i32GeSTraverse(res, i32.GeS)
    case (res, i32.GeU) => i32GeUTraverse(res, i32.GeU)
    case (res, i64.Eq)  => i64EqTraverse(res, i64.Eq)
    case (res, i64.Ne)  => i64NeTraverse(res, i64.Ne)
    case (res, i64.LtS) => i64LtSTraverse(res, i64.LtS)
    case (res, i64.LtU) => i64LtUTraverse(res, i64.LtU)
    case (res, i64.GtS) => i64GtSTraverse(res, i64.GtS)
    case (res, i64.GtU) => i64GtUTraverse(res, i64.GtU)
    case (res, i64.LeS) => i64LeSTraverse(res, i64.LeS)
    case (res, i64.LeU) => i64LeUTraverse(res, i64.LeU)
    case (res, i64.GeS) => i64GeSTraverse(res, i64.GeS)
    case (res, i64.GeU) => i64GeUTraverse(res, i64.GeU)
    case (res, f32.Eq)  => f32EqTraverse(res, f32.Eq)
    case (res, f32.Ne)  => f32NeTraverse(res, f32.Ne)
    case (res, f32.Lt)  => f32LtTraverse(res, f32.Lt)
    case (res, f32.Gt)  => f32GtTraverse(res, f32.Gt)
    case (res, f32.Le)  => f32LeTraverse(res, f32.Le)
    case (res, f32.Ge)  => f32GeTraverse(res, f32.Ge)
    case (res, f64.Eq)  => f64EqTraverse(res, f64.Eq)
    case (res, f64.Ne)  => f64NeTraverse(res, f64.Ne)
    case (res, f64.Lt)  => f64LtTraverse(res, f64.Lt)
    case (res, f64.Gt)  => f64GtTraverse(res, f64.Gt)
    case (res, f64.Le)  => f64LeTraverse(res, f64.Le)
    case (res, f64.Ge)  => f64GeTraverse(res, f64.Ge)
  }
  val vectorRelopTraverse: (Res, VectorRelop) => F[Res] = {
    case (res, i8x16.Eq)     => i8x16EqTraverse(res, i8x16.Eq)
    case (res, i8x16.Ne)     => i8x16NeTraverse(res, i8x16.Ne)
    case (res, i8x16.LtS)    => i8x16LtSTraverse(res, i8x16.LtS)
    case (res, i8x16.LtU)    => i8x16LtUTraverse(res, i8x16.LtU)
    case (res, i8x16.GtS)    => i8x16GtSTraverse(res, i8x16.GtS)
    case (res, i8x16.GtU)    => i8x16GtUTraverse(res, i8x16.GtU)
    case (res, i8x16.LeS)    => i8x16LeSTraverse(res, i8x16.LeS)
    case (res, i8x16.LeU)    => i8x16LeUTraverse(res, i8x16.LeU)
    case (res, i8x16.GeS)    => i8x16GeSTraverse(res, i8x16.GeS)
    case (res, i8x16.GeU)    => i8x16GeUTraverse(res, i8x16.GeU)

    case (res, i16x8.Eq)     => i16x8EqTraverse(res, i16x8.Eq)
    case (res, i16x8.Ne)     => i16x8NeTraverse(res, i16x8.Ne)
    case (res, i16x8.LtS)    => i16x8LtSTraverse(res, i16x8.LtS)
    case (res, i16x8.LtU)    => i16x8LtUTraverse(res, i16x8.LtU)
    case (res, i16x8.GtS)    => i16x8GtSTraverse(res, i16x8.GtS)
    case (res, i16x8.GtU)    => i16x8GtUTraverse(res, i16x8.GtU)
    case (res, i16x8.LeS)    => i16x8LeSTraverse(res, i16x8.LeS)
    case (res, i16x8.LeU)    => i16x8LeUTraverse(res, i16x8.LeU)
    case (res, i16x8.GeS)    => i16x8GeSTraverse(res, i16x8.GeS)
    case (res, i16x8.GeU)    => i16x8GeUTraverse(res, i16x8.GeU)

    case (res, i32x4.Eq)     => i32x4EqTraverse(res, i32x4.Eq)
    case (res, i32x4.Ne)     => i32x4NeTraverse(res, i32x4.Ne)
    case (res, i32x4.LtS)    => i32x4LtSTraverse(res, i32x4.LtS)
    case (res, i32x4.LtU)    => i32x4LtUTraverse(res, i32x4.LtU)
    case (res, i32x4.GtS)    => i32x4GtSTraverse(res, i32x4.GtS)
    case (res, i32x4.GtU)    => i32x4GtUTraverse(res, i32x4.GtU)
    case (res, i32x4.LeS)    => i32x4LeSTraverse(res, i32x4.LeS)
    case (res, i32x4.LeU)    => i32x4LeUTraverse(res, i32x4.LeU)
    case (res, i32x4.GeS)    => i32x4GeSTraverse(res, i32x4.GeS)
    case (res, i32x4.GeU)    => i32x4GeUTraverse(res, i32x4.GeU)

    case (res, i64x2.Eq)     => i64x2EqTraverse(res, i64x2.Eq)
    case (res, i64x2.Ne)     => i64x2NeTraverse(res, i64x2.Ne)
    case (res, i64x2.LtS)    => i64x2LtSTraverse(res, i64x2.LtS)
    case (res, i64x2.GtS)    => i64x2GtSTraverse(res, i64x2.GtS)
    case (res, i64x2.LeS)    => i64x2LeSTraverse(res, i64x2.LeS)
    case (res, i64x2.GeS)    => i64x2GeSTraverse(res, i64x2.GeS)

    case (res, f32x4.Eq)     => f32x4EqTraverse(res, f32x4.Eq)
    case (res, f32x4.Ne)     => f32x4NeTraverse(res, f32x4.Ne)
    case (res, f32x4.Lt)     => f32x4LtTraverse(res, f32x4.Lt)
    case (res, f32x4.Gt)     => f32x4GtTraverse(res, f32x4.Gt)
    case (res, f32x4.Le)     => f32x4LeTraverse(res, f32x4.Le)
    case (res, f32x4.Ge)     => f32x4GeTraverse(res, f32x4.Ge)

    case (res, f64x2.Eq)     => f64x2EqTraverse(res, f64x2.Eq)
    case (res, f64x2.Ne)     => f64x2NeTraverse(res, f64x2.Ne)
    case (res, f64x2.Lt)     => f64x2LtTraverse(res, f64x2.Lt)
    case (res, f64x2.Gt)     => f64x2GtTraverse(res, f64x2.Gt)
    case (res, f64x2.Le)     => f64x2LeTraverse(res, f64x2.Le)
    case (res, f64x2.Ge)     => f64x2GeTraverse(res, f64x2.Ge)
  }
  val varInstTraverse: (Res, VarInst) => F[Res] = {
    case (res, v @ LocalGet(_))  => localGetTraverse(res, v)
    case (res, v @ LocalSet(_))  => localSetTraverse(res, v)
    case (res, v @ LocalTee(_))  => localTeeTraverse(res, v)
    case (res, v @ GlobalGet(_)) => globalGetTraverse(res, v)
    case (res, v @ GlobalSet(_)) => globalSetTraverse(res, v)
  }

  var tableInstTraverse: (Res, TableInst) => F[Res] = {
    case (res, v @ TableGet(_)) => tableGetTraverse(res, v)
    case (res, v @ TableSet(_)) => tableSetTraverse(res, v)
  }

  var tableMiscOpTraverse: (Res, TableMiscOp) => F[Res] = {
    case (res, v @ TableSize(_)) => tableSizeTraverse(res, v)
    case (res, v @ TableGrow(_)) => tableGrowTraverse(res, v)
    case (res, v @ TableFill(_)) => tableFillTraverse(res, v)
    case (res, v @ TableCopy(_,_)) => tableCopyTraverse(res, v)
    case (res, v @ TableInit(_,_)) => tableInitTraverse(res, v)
    case (res, v @ ElemDrop(_)) => elemDropTraverse(res, v)
  }

  var referenceInstTraverse: (Res, ReferenceInst) => F[Res] = {
    case (res, v @ RefNull(_)) => refNullTraverse(res, v)
    case (res, v @ RefFunc(_)) => refFuncTraverse(res, v)
    case (res, v @ RefExtern(_)) => refExternTraverse(res, v)
    case (res, _ @ RefIsNull) => refIsNullTraverse(res, RefIsNull)

  }
  val i32ConstTraverse: (Res, i32.Const) => F[Res] = fst
  val i32ClzTraverse: (Res, i32.Clz.type) => F[Res] = fst
  val i32CtzTraverse: (Res, i32.Ctz.type) => F[Res] = fst
  val i32PopcntTraverse: (Res, i32.Popcnt.type) => F[Res] = fst
  val i32Extend8STraverse: (Res, i32.Extend8S.type) => F[Res] = fst
  val i32Extend16STraverse: (Res, i32.Extend16S.type) => F[Res] = fst
  val i32AddTraverse: (Res, i32.Add.type) => F[Res] = fst
  val i32SubTraverse: (Res, i32.Sub.type) => F[Res] = fst
  val i32MulTraverse: (Res, i32.Mul.type) => F[Res] = fst
  val i32DivSTraverse: (Res, i32.DivS.type) => F[Res] = fst
  val i32DivUTraverse: (Res, i32.DivU.type) => F[Res] = fst
  val i32RemSTraverse: (Res, i32.RemS.type) => F[Res] = fst
  val i32RemUTraverse: (Res, i32.RemU.type) => F[Res] = fst
  val i32AndTraverse: (Res, i32.And.type) => F[Res] = fst
  val i32OrTraverse: (Res, i32.Or.type) => F[Res] = fst
  val i32XorTraverse: (Res, i32.Xor.type) => F[Res] = fst
  val i32ShlTraverse: (Res, i32.Shl.type) => F[Res] = fst
  val i32ShrSTraverse: (Res, i32.ShrS.type) => F[Res] = fst
  val i32ShrUTraverse: (Res, i32.ShrU.type) => F[Res] = fst
  val i32RotlTraverse: (Res, i32.Rotl.type) => F[Res] = fst
  val i32RotrTraverse: (Res, i32.Rotr.type) => F[Res] = fst
  val i32EqzTraverse: (Res, i32.Eqz.type) => F[Res] = fst
  val i32EqTraverse: (Res, i32.Eq.type) => F[Res] = fst
  val i32NeTraverse: (Res, i32.Ne.type) => F[Res] = fst
  val i32LtSTraverse: (Res, i32.LtS.type) => F[Res] = fst
  val i32LtUTraverse: (Res, i32.LtU.type) => F[Res] = fst
  val i32GtSTraverse: (Res, i32.GtS.type) => F[Res] = fst
  val i32GtUTraverse: (Res, i32.GtU.type) => F[Res] = fst
  val i32LeSTraverse: (Res, i32.LeS.type) => F[Res] = fst
  val i32LeUTraverse: (Res, i32.LeU.type) => F[Res] = fst
  val i32GeSTraverse: (Res, i32.GeS.type) => F[Res] = fst
  val i32GeUTraverse: (Res, i32.GeU.type) => F[Res] = fst
  val i32WrapI64Traverse: (Res, i32.WrapI64.type) => F[Res] = fst
  val i32TruncSF32Traverse: (Res, i32.TruncSF32.type) => F[Res] = fst
  val i32TruncUF32Traverse: (Res, i32.TruncUF32.type) => F[Res] = fst
  val i32TruncSF64Traverse: (Res, i32.TruncSF64.type) => F[Res] = fst
  val i32TruncUF64Traverse: (Res, i32.TruncUF64.type) => F[Res] = fst
  val i32TruncSatSF32Traverse: (Res, i32.TruncSatSF32.type) => F[Res] = fst
  val i32TruncSatUF32Traverse: (Res, i32.TruncSatUF32.type) => F[Res] = fst
  val i32TruncSatSF64Traverse: (Res, i32.TruncSatSF64.type) => F[Res] = fst
  val i32TruncSatUF64Traverse: (Res, i32.TruncSatUF64.type) => F[Res] = fst
  val i32ReinterpretF32Traverse: (Res, i32.ReinterpretF32.type) => F[Res] = fst
  val i32LoadTraverse: (Res, i32.Load) => F[Res] = fst
  val i32StoreTraverse: (Res, i32.Store) => F[Res] = fst
  val i32Load8STraverse: (Res, i32.Load8S) => F[Res] = fst
  val i32Load8UTraverse: (Res, i32.Load8U) => F[Res] = fst
  val i32Load16STraverse: (Res, i32.Load16S) => F[Res] = fst
  val i32Load16UTraverse: (Res, i32.Load16U) => F[Res] = fst
  val i32Store8Traverse: (Res, i32.Store8) => F[Res] = fst
  val i32Store16Traverse: (Res, i32.Store16) => F[Res] = fst
  val i64ConstTraverse: (Res, i64.Const) => F[Res] = fst
  val i64ClzTraverse: (Res, i64.Clz.type) => F[Res] = fst
  val i64CtzTraverse: (Res, i64.Ctz.type) => F[Res] = fst
  val i64PopcntTraverse: (Res, i64.Popcnt.type) => F[Res] = fst
  val i64Extend8STraverse: (Res, i64.Extend8S.type) => F[Res] = fst
  val i64Extend16STraverse: (Res, i64.Extend16S.type) => F[Res] = fst
  val i64Extend32STraverse: (Res, i64.Extend32S.type) => F[Res] = fst
  val i64AddTraverse: (Res, i64.Add.type) => F[Res] = fst
  val i64SubTraverse: (Res, i64.Sub.type) => F[Res] = fst
  val i64MulTraverse: (Res, i64.Mul.type) => F[Res] = fst
  val i64DivSTraverse: (Res, i64.DivS.type) => F[Res] = fst
  val i64DivUTraverse: (Res, i64.DivU.type) => F[Res] = fst
  val i64RemSTraverse: (Res, i64.RemS.type) => F[Res] = fst
  val i64RemUTraverse: (Res, i64.RemU.type) => F[Res] = fst
  val i64AndTraverse: (Res, i64.And.type) => F[Res] = fst
  val i64OrTraverse: (Res, i64.Or.type) => F[Res] = fst
  val i64XorTraverse: (Res, i64.Xor.type) => F[Res] = fst
  val i64ShlTraverse: (Res, i64.Shl.type) => F[Res] = fst
  val i64ShrSTraverse: (Res, i64.ShrS.type) => F[Res] = fst
  val i64ShrUTraverse: (Res, i64.ShrU.type) => F[Res] = fst
  val i64RotlTraverse: (Res, i64.Rotl.type) => F[Res] = fst
  val i64RotrTraverse: (Res, i64.Rotr.type) => F[Res] = fst
  val i64EqzTraverse: (Res, i64.Eqz.type) => F[Res] = fst
  val i64EqTraverse: (Res, i64.Eq.type) => F[Res] = fst
  val i64NeTraverse: (Res, i64.Ne.type) => F[Res] = fst
  val i64LtSTraverse: (Res, i64.LtS.type) => F[Res] = fst
  val i64LtUTraverse: (Res, i64.LtU.type) => F[Res] = fst
  val i64GtSTraverse: (Res, i64.GtS.type) => F[Res] = fst
  val i64GtUTraverse: (Res, i64.GtU.type) => F[Res] = fst
  val i64LeSTraverse: (Res, i64.LeS.type) => F[Res] = fst
  val i64LeUTraverse: (Res, i64.LeU.type) => F[Res] = fst
  val i64GeSTraverse: (Res, i64.GeS.type) => F[Res] = fst
  val i64GeUTraverse: (Res, i64.GeU.type) => F[Res] = fst
  val i64ExtendSI32Traverse: (Res, i64.ExtendSI32.type) => F[Res] = fst
  val i64ExtendUI32Traverse: (Res, i64.ExtendUI32.type) => F[Res] = fst
  val i64TruncSF32Traverse: (Res, i64.TruncSF32.type) => F[Res] = fst
  val i64TruncUF32Traverse: (Res, i64.TruncUF32.type) => F[Res] = fst
  val i64TruncSF64Traverse: (Res, i64.TruncSF64.type) => F[Res] = fst
  val i64TruncUF64Traverse: (Res, i64.TruncUF64.type) => F[Res] = fst
  val i64TruncSatSF32Traverse: (Res, i64.TruncSatSF32.type) => F[Res] = fst
  val i64TruncSatUF32Traverse: (Res, i64.TruncSatUF32.type) => F[Res] = fst
  val i64TruncSatSF64Traverse: (Res, i64.TruncSatSF64.type) => F[Res] = fst
  val i64TruncSatUF64Traverse: (Res, i64.TruncSatUF64.type) => F[Res] = fst
  val i64ReinterpretF64Traverse: (Res, i64.ReinterpretF64.type) => F[Res] = fst
  val i64LoadTraverse: (Res, i64.Load) => F[Res] = fst
  val i64StoreTraverse: (Res, i64.Store) => F[Res] = fst
  val i64Load8STraverse: (Res, i64.Load8S) => F[Res] = fst
  val i64Load8UTraverse: (Res, i64.Load8U) => F[Res] = fst
  val i64Load16STraverse: (Res, i64.Load16S) => F[Res] = fst
  val i64Load16UTraverse: (Res, i64.Load16U) => F[Res] = fst
  val i64Load32STraverse: (Res, i64.Load32S) => F[Res] = fst
  val i64Load32UTraverse: (Res, i64.Load32U) => F[Res] = fst
  val i64Store8Traverse: (Res, i64.Store8) => F[Res] = fst
  val i64Store16Traverse: (Res, i64.Store16) => F[Res] = fst
  val i64Store32Traverse: (Res, i64.Store32) => F[Res] = fst
  val f32ConstTraverse: (Res, f32.Const) => F[Res] = fst
  val f32AbsTraverse: (Res, f32.Abs.type) => F[Res] = fst
  val f32NegTraverse: (Res, f32.Neg.type) => F[Res] = fst
  val f32SqrtTraverse: (Res, f32.Sqrt.type) => F[Res] = fst
  val f32CeilTraverse: (Res, f32.Ceil.type) => F[Res] = fst
  val f32FloorTraverse: (Res, f32.Floor.type) => F[Res] = fst
  val f32TruncTraverse: (Res, f32.Trunc.type) => F[Res] = fst
  val f32NearestTraverse: (Res, f32.Nearest.type) => F[Res] = fst
  val f32AddTraverse: (Res, f32.Add.type) => F[Res] = fst
  val f32SubTraverse: (Res, f32.Sub.type) => F[Res] = fst
  val f32MulTraverse: (Res, f32.Mul.type) => F[Res] = fst
  val f32DivTraverse: (Res, f32.Div.type) => F[Res] = fst
  val f32MinTraverse: (Res, f32.Min.type) => F[Res] = fst
  val f32MaxTraverse: (Res, f32.Max.type) => F[Res] = fst
  val f32CopysignTraverse: (Res, f32.Copysign.type) => F[Res] = fst
  val f32EqTraverse: (Res, f32.Eq.type) => F[Res] = fst
  val f32NeTraverse: (Res, f32.Ne.type) => F[Res] = fst
  val f32LtTraverse: (Res, f32.Lt.type) => F[Res] = fst
  val f32GtTraverse: (Res, f32.Gt.type) => F[Res] = fst
  val f32LeTraverse: (Res, f32.Le.type) => F[Res] = fst
  val f32GeTraverse: (Res, f32.Ge.type) => F[Res] = fst
  val f32DemoteF64Traverse: (Res, f32.DemoteF64.type) => F[Res] = fst
  val f32ConvertSI32Traverse: (Res, f32.ConvertSI32.type) => F[Res] = fst
  val f32ConvertUI32Traverse: (Res, f32.ConvertUI32.type) => F[Res] = fst
  val f32ConvertSI64Traverse: (Res, f32.ConvertSI64.type) => F[Res] = fst
  val f32ConvertUI64Traverse: (Res, f32.ConvertUI64.type) => F[Res] = fst
  val f32ReinterpretI32Traverse: (Res, f32.ReinterpretI32.type) => F[Res] = fst
  val f32LoadTraverse: (Res, f32.Load) => F[Res] = fst
  val f32StoreTraverse: (Res, f32.Store) => F[Res] = fst
  val f64ConstTraverse: (Res, f64.Const) => F[Res] = fst
  val f64AbsTraverse: (Res, f64.Abs.type) => F[Res] = fst
  val f64NegTraverse: (Res, f64.Neg.type) => F[Res] = fst
  val f64SqrtTraverse: (Res, f64.Sqrt.type) => F[Res] = fst
  val f64CeilTraverse: (Res, f64.Ceil.type) => F[Res] = fst
  val f64FloorTraverse: (Res, f64.Floor.type) => F[Res] = fst
  val f64TruncTraverse: (Res, f64.Trunc.type) => F[Res] = fst
  val f64NearestTraverse: (Res, f64.Nearest.type) => F[Res] = fst
  val f64AddTraverse: (Res, f64.Add.type) => F[Res] = fst
  val f64SubTraverse: (Res, f64.Sub.type) => F[Res] = fst
  val f64MulTraverse: (Res, f64.Mul.type) => F[Res] = fst
  val f64DivTraverse: (Res, f64.Div.type) => F[Res] = fst
  val f64MinTraverse: (Res, f64.Min.type) => F[Res] = fst
  val f64MaxTraverse: (Res, f64.Max.type) => F[Res] = fst
  val f64CopysignTraverse: (Res, f64.Copysign.type) => F[Res] = fst
  val f64EqTraverse: (Res, f64.Eq.type) => F[Res] = fst
  val f64NeTraverse: (Res, f64.Ne.type) => F[Res] = fst
  val f64LtTraverse: (Res, f64.Lt.type) => F[Res] = fst
  val f64GtTraverse: (Res, f64.Gt.type) => F[Res] = fst
  val f64LeTraverse: (Res, f64.Le.type) => F[Res] = fst
  val f64GeTraverse: (Res, f64.Ge.type) => F[Res] = fst
  val f64PromoteF32Traverse: (Res, f64.PromoteF32.type) => F[Res] = fst
  val f64ConvertSI32Traverse: (Res, f64.ConvertSI32.type) => F[Res] = fst
  val f64ConvertUI32Traverse: (Res, f64.ConvertUI32.type) => F[Res] = fst
  val f64ConvertSI64Traverse: (Res, f64.ConvertSI64.type) => F[Res] = fst
  val f64ConvertUI64Traverse: (Res, f64.ConvertUI64.type) => F[Res] = fst
  val f64ReinterpretI64Traverse: (Res, f64.ReinterpretI64.type) => F[Res] = fst
  val f64LoadTraverse: (Res, f64.Load) => F[Res] = fst
  val f64StoreTraverse: (Res, f64.Store) => F[Res] = fst

  val v128LoadTraverse: (Res, v128.Load) => F[Res] = fst
  val v128Load8x8STraverse: (Res, v128.Load8x8S) => F[Res] = fst
  val v128Load8x8UTraverse: (Res, v128.Load8x8U) => F[Res] = fst
  val v128Load16x4STraverse: (Res, v128.Load16x4S) => F[Res] = fst
  val v128Load16x4UTraverse: (Res, v128.Load16x4U) => F[Res] = fst
  val v128Load32x2STraverse: (Res, v128.Load32x2S) => F[Res] = fst
  val v128Load32x2UTraverse: (Res, v128.Load32x2U) => F[Res] = fst
  val v128Load8SplatTraverse: (Res, v128.Load8Splat) => F[Res] = fst
  val v128Load16SplatTraverse: (Res, v128.Load16Splat) => F[Res] = fst
  val v128Load32SplatTraverse: (Res, v128.Load32Splat) => F[Res] = fst
  val v128Load64SplatTraverse: (Res, v128.Load64Splat) => F[Res] = fst
  val v128Load32ZeroTraverse: (Res, v128.Load32Zero) => F[Res] = fst
  val v128Load64ZeroTraverse: (Res, v128.Load64Zero) => F[Res] = fst
  val v128StoreTraverse: (Res, v128.Store) => F[Res] = fst
  val v128Load8LaneTraverse: (Res, v128.Load8Lane) => F[Res] = fst
  val v128Load16LaneTraverse: (Res, v128.Load16Lane) => F[Res] = fst
  val v128Load32LaneTraverse: (Res, v128.Load32Lane) => F[Res] = fst
  val v128Load64LaneTraverse: (Res, v128.Load64Lane) => F[Res] = fst
  val v128Store8LaneTraverse: (Res, v128.Store8Lane) => F[Res] = fst
  val v128Store16LaneTraverse: (Res, v128.Store16Lane) => F[Res] = fst
  val v128Store32LaneTraverse: (Res, v128.Store32Lane) => F[Res] = fst
  val v128Store64LaneTraverse: (Res, v128.Store64Lane) => F[Res] = fst
  val v128ConstTraverse: (Res, v128.Const) => F[Res] = fst
  val v128NotTraverse: (Res, v128.Not.type) => F[Res] = fst
  val v128AndTraverse: (Res, v128.And.type) => F[Res] = fst
  val v128AndNotTraverse: (Res, v128.AndNot.type) => F[Res] = fst
  val v128OrTraverse: (Res, v128.Or.type) => F[Res] = fst
  val v128XorTraverse: (Res, v128.Xor.type) => F[Res] = fst
  val v128BitSelectTraverse: (Res, v128.BitSelect.type) => F[Res] = fst
  val v128AnyTrueTraverse: (Res, v128.AnyTrue.type) => F[Res] = fst

  val i8x16ExtractLaneSTraverse: (Res, i8x16.ExtractLaneS) => F[Res] = fst
  val i8x16ExtractLaneUTraverse: (Res, i8x16.ExtractLaneU) => F[Res] = fst
  val i8x16ReplaceLaneTraverse: (Res, i8x16.ReplaceLane) => F[Res] = fst
  val i8x16ShuffleTraverse: (Res, i8x16.Shuffle) => F[Res] = fst
  val i8x16SwizzleTraverse: (Res, i8x16.Swizzle.type) => F[Res] = fst
  val i8x16SplatTraverse: (Res, i8x16.Splat.type) => F[Res] = fst
  val i8x16EqTraverse: (Res, i8x16.Eq.type) => F[Res] = fst
  val i8x16NeTraverse: (Res, i8x16.Ne.type) => F[Res] = fst
  val i8x16LtSTraverse: (Res, i8x16.LtS.type) => F[Res] = fst
  val i8x16LtUTraverse: (Res, i8x16.LtU.type) => F[Res] = fst
  val i8x16GtSTraverse: (Res, i8x16.GtS.type) => F[Res] = fst
  val i8x16GtUTraverse: (Res, i8x16.GtU.type) => F[Res] = fst
  val i8x16LeSTraverse: (Res, i8x16.LeS.type) => F[Res] = fst
  val i8x16LeUTraverse: (Res, i8x16.LeU.type) => F[Res] = fst
  val i8x16GeSTraverse: (Res, i8x16.GeS.type) => F[Res] = fst
  val i8x16GeUTraverse: (Res, i8x16.GeU.type) => F[Res] = fst
  val i8x16AbsTraverse: (Res, i8x16.Abs.type) => F[Res] = fst
  val i8x16NegTraverse: (Res, i8x16.Neg.type) => F[Res] = fst
  val i8x16PopcntTraverse: (Res, i8x16.Popcnt.type) => F[Res] = fst
  val i8x16AllTrueTraverse: (Res, i8x16.AllTrue.type) => F[Res] = fst
  val i8x16BitmaskTraverse: (Res, i8x16.Bitmask.type) => F[Res] = fst
  val i8x16NarrowI16x8STraverse: (Res, i8x16.NarrowI16x8S.type) => F[Res] = fst
  val i8x16NarrowI16x8UTraverse: (Res, i8x16.NarrowI16x8U.type) => F[Res] = fst
  val i8x16ShlTraverse: (Res, i8x16.Shl.type) => F[Res] = fst
  val i8x16ShrSTraverse: (Res, i8x16.ShrS.type) => F[Res] = fst
  val i8x16ShrUTraverse: (Res, i8x16.ShrU.type) => F[Res] = fst
  val i8x16AddTraverse: (Res, i8x16.Add.type) => F[Res] = fst
  val i8x16AddSatSTraverse: (Res, i8x16.AddSatS.type) => F[Res] = fst
  val i8x16AddSatUTraverse: (Res, i8x16.AddSatU.type) => F[Res] = fst
  val i8x16SubTraverse: (Res, i8x16.Sub.type) => F[Res] = fst
  val i8x16SubSatSTraverse: (Res, i8x16.SubSatS.type) => F[Res] = fst
  val i8x16SubSatUTraverse: (Res, i8x16.SubSatU.type) => F[Res] = fst
  val i8x16MinSTraverse: (Res, i8x16.MinS.type) => F[Res] = fst
  val i8x16MinUTraverse: (Res, i8x16.MinU.type) => F[Res] = fst
  val i8x16MaxSTraverse: (Res, i8x16.MaxS.type) => F[Res] = fst
  val i8x16MaxUTraverse: (Res, i8x16.MaxU.type) => F[Res] = fst
  val i8x16AvgrUTraverse: (Res, i8x16.AvgrU.type) => F[Res] = fst
  val i8x16RelaxedSwizzleTraverse: (Res, i8x16.RelaxedSwizzle.type) => F[Res] = fst
  val i8x16RelaxedLaneselectTraverse: (Res, i8x16.RelaxedLaneselect.type) => F[Res] = fst

  val i16x8ExtractLaneSTraverse: (Res, i16x8.ExtractLaneS) => F[Res] = fst
  val i16x8ExtractLaneUTraverse: (Res, i16x8.ExtractLaneU) => F[Res] = fst
  val i16x8ReplaceLaneTraverse: (Res, i16x8.ReplaceLane) => F[Res] = fst
  val i16x8SplatTraverse: (Res, i16x8.Splat.type) => F[Res] = fst
  val i16x8EqTraverse: (Res, i16x8.Eq.type) => F[Res] = fst
  val i16x8NeTraverse: (Res, i16x8.Ne.type) => F[Res] = fst
  val i16x8LtSTraverse: (Res, i16x8.LtS.type) => F[Res] = fst
  val i16x8LtUTraverse: (Res, i16x8.LtU.type) => F[Res] = fst
  val i16x8GtSTraverse: (Res, i16x8.GtS.type) => F[Res] = fst
  val i16x8GtUTraverse: (Res, i16x8.GtU.type) => F[Res] = fst
  val i16x8LeSTraverse: (Res, i16x8.LeS.type) => F[Res] = fst
  val i16x8LeUTraverse: (Res, i16x8.LeU.type) => F[Res] = fst
  val i16x8GeSTraverse: (Res, i16x8.GeS.type) => F[Res] = fst
  val i16x8GeUTraverse: (Res, i16x8.GeU.type) => F[Res] = fst
  val i16x8ExtaddPairwiseI8x16STraverse: (Res, i16x8.ExtaddPairwiseI8x16S.type) => F[Res] = fst
  val i16x8ExtaddPairwiseI8x16UTraverse: (Res, i16x8.ExtaddPairwiseI8x16U.type) => F[Res] = fst
  val i16x8AbsTraverse: (Res, i16x8.Abs.type) => F[Res] = fst
  val i16x8NegTraverse: (Res, i16x8.Neg.type) => F[Res] = fst
  val i16x8Q15MulrSatSTraverse: (Res, i16x8.Q15MulrSatS.type) => F[Res] = fst
  val i16x8AllTrueTraverse: (Res, i16x8.AllTrue.type) => F[Res] = fst
  val i16x8BitmaskTraverse: (Res, i16x8.Bitmask.type) => F[Res] = fst
  val i16x8NarrowI32x4STraverse: (Res, i16x8.NarrowI32x4S.type) => F[Res] = fst
  val i16x8NarrowI32x4UTraverse: (Res, i16x8.NarrowI32x4U.type) => F[Res] = fst
  val i16x8ExtendLowI8x16STraverse: (Res, i16x8.ExtendLowI8x16S.type) => F[Res] = fst
  val i16x8ExtendHighI8x16STraverse: (Res, i16x8.ExtendHighI8x16S.type) => F[Res] = fst
  val i16x8ExtendLowI8x16UTraverse: (Res, i16x8.ExtendLowI8x16U.type) => F[Res] = fst
  val i16x8ExtendHighI8x16UTraverse: (Res, i16x8.ExtendHighI8x16U.type) => F[Res] = fst
  val i16x8ShlTraverse: (Res, i16x8.Shl.type) => F[Res] = fst
  val i16x8ShrSTraverse: (Res, i16x8.ShrS.type) => F[Res] = fst
  val i16x8ShrUTraverse: (Res, i16x8.ShrU.type) => F[Res] = fst
  val i16x8AddTraverse: (Res, i16x8.Add.type) => F[Res] = fst
  val i16x8AddSatSTraverse: (Res, i16x8.AddSatS.type) => F[Res] = fst
  val i16x8AddSatUTraverse: (Res, i16x8.AddSatU.type) => F[Res] = fst
  val i16x8SubTraverse: (Res, i16x8.Sub.type) => F[Res] = fst
  val i16x8SubSatSTraverse: (Res, i16x8.SubSatS.type) => F[Res] = fst
  val i16x8SubSatUTraverse: (Res, i16x8.SubSatU.type) => F[Res] = fst
  val i16x8MulTraverse: (Res, i16x8.Mul.type) => F[Res] = fst
  val i16x8MinSTraverse: (Res, i16x8.MinS.type) => F[Res] = fst
  val i16x8MinUTraverse: (Res, i16x8.MinU.type) => F[Res] = fst
  val i16x8MaxSTraverse: (Res, i16x8.MaxS.type) => F[Res] = fst
  val i16x8MaxUTraverse: (Res, i16x8.MaxU.type) => F[Res] = fst
  val i16x8AvgrUTraverse: (Res, i16x8.AvgrU.type) => F[Res] = fst
  val i16x8ExtmulLowI8x16STraverse: (Res, i16x8.ExtmulLowI8x16S.type) => F[Res] = fst
  val i16x8ExtmulHighI8x16STraverse: (Res, i16x8.ExtmulHighI8x16S.type) => F[Res] = fst
  val i16x8ExtmulLowI8x16UTraverse: (Res, i16x8.ExtmulLowI8x16U.type) => F[Res] = fst
  val i16x8ExtmulHighI8x16UTraverse: (Res, i16x8.ExtmulHighI8x16U.type) => F[Res] = fst
  val i16x8RelaxedLaneselectTraverse: (Res, i16x8.RelaxedLaneselect.type) => F[Res] = fst
  val i16x8RelaxedQ15MulrSTraverse: (Res, i16x8.RelaxedQ15MulrS.type) => F[Res] = fst
  val i16x8RelaxedDotI8x16I7x16STraverse: (Res, i16x8.RelaxedDotI8x16I7x16S.type) => F[Res] = fst

  val i32x4ExtractLaneTraverse: (Res, i32x4.ExtractLane) => F[Res] = fst
  val i32x4ReplaceLaneTraverse: (Res, i32x4.ReplaceLane) => F[Res] = fst
  val i32x4SplatTraverse: (Res, i32x4.Splat.type) => F[Res] = fst
  val i32x4EqTraverse: (Res, i32x4.Eq.type) => F[Res] = fst
  val i32x4NeTraverse: (Res, i32x4.Ne.type) => F[Res] = fst
  val i32x4LtSTraverse: (Res, i32x4.LtS.type) => F[Res] = fst
  val i32x4LtUTraverse: (Res, i32x4.LtU.type) => F[Res] = fst
  val i32x4GtSTraverse: (Res, i32x4.GtS.type) => F[Res] = fst
  val i32x4GtUTraverse: (Res, i32x4.GtU.type) => F[Res] = fst
  val i32x4LeSTraverse: (Res, i32x4.LeS.type) => F[Res] = fst
  val i32x4LeUTraverse: (Res, i32x4.LeU.type) => F[Res] = fst
  val i32x4GeSTraverse: (Res, i32x4.GeS.type) => F[Res] = fst
  val i32x4GeUTraverse: (Res, i32x4.GeU.type) => F[Res] = fst
  val i32x4ExtaddPairwiseI16x8STraverse: (Res, i32x4.ExtaddPairwiseI16x8S.type) => F[Res] = fst
  val i32x4ExtaddPairwiseI16x8UTraverse: (Res, i32x4.ExtaddPairwiseI16x8U.type) => F[Res] = fst
  val i32x4AbsTraverse: (Res, i32x4.Abs.type) => F[Res] = fst
  val i32x4NegTraverse: (Res, i32x4.Neg.type) => F[Res] = fst
  val i32x4AllTrueTraverse: (Res, i32x4.AllTrue.type) => F[Res] = fst
  val i32x4BitmaskTraverse: (Res, i32x4.Bitmask.type) => F[Res] = fst
  val i32x4ExtendLowI16x8STraverse: (Res, i32x4.ExtendLowI16x8S.type) => F[Res] = fst
  val i32x4ExtendHighI16x8STraverse: (Res, i32x4.ExtendHighI16x8S.type) => F[Res] = fst
  val i32x4ExtendLowI16x8UTraverse: (Res, i32x4.ExtendLowI16x8U.type) => F[Res] = fst
  val i32x4ExtendHighI16x8UTraverse: (Res, i32x4.ExtendHighI16x8U.type) => F[Res] = fst
  val i32x4ShlTraverse: (Res, i32x4.Shl.type) => F[Res] = fst
  val i32x4ShrSTraverse: (Res, i32x4.ShrS.type) => F[Res] = fst
  val i32x4ShrUTraverse: (Res, i32x4.ShrU.type) => F[Res] = fst
  val i32x4AddTraverse: (Res, i32x4.Add.type) => F[Res] = fst
  val i32x4SubTraverse: (Res, i32x4.Sub.type) => F[Res] = fst
  val i32x4MulTraverse: (Res, i32x4.Mul.type) => F[Res] = fst
  val i32x4MinSTraverse: (Res, i32x4.MinS.type) => F[Res] = fst
  val i32x4MinUTraverse: (Res, i32x4.MinU.type) => F[Res] = fst
  val i32x4MaxSTraverse: (Res, i32x4.MaxS.type) => F[Res] = fst
  val i32x4MaxUTraverse: (Res, i32x4.MaxU.type) => F[Res] = fst
  val i32x4DotI16x8STraverse: (Res, i32x4.DotI16x8S.type) => F[Res] = fst
  val i32x4ExtmulLowI16x8STraverse: (Res, i32x4.ExtmulLowI16x8S.type) => F[Res] = fst
  val i32x4ExtmulHighI16x8STraverse: (Res, i32x4.ExtmulHighI16x8S.type) => F[Res] = fst
  val i32x4ExtmulLowI16x8UTraverse: (Res, i32x4.ExtmulLowI16x8U.type) => F[Res] = fst
  val i32x4ExtmulHighI16x8UTraverse: (Res, i32x4.ExtmulHighI16x8U.type) => F[Res] = fst
  val i32x4TruncSatF32x4STraverse: (Res, i32x4.TruncSatF32x4S.type) => F[Res] = fst
  val i32x4TruncSatF32x4UTraverse: (Res, i32x4.TruncSatF32x4U.type) => F[Res] = fst
  val i32x4TruncSatF64x2SZeroTraverse: (Res, i32x4.TruncSatF64x2SZero.type) => F[Res] = fst
  val i32x4TruncSatF64x2UZeroTraverse: (Res, i32x4.TruncSatF64x2UZero.type) => F[Res] = fst
  val i32x4RelaxedTruncF32x4STraverse: (Res, i32x4.RelaxedTruncF32x4S.type) => F[Res] = fst
  val i32x4RelaxedTruncF32x4UTraverse: (Res, i32x4.RelaxedTruncF32x4U.type) => F[Res] = fst
  val i32x4RelaxedTruncF64x2SZeroTraverse: (Res, i32x4.RelaxedTruncF64x2SZero.type) => F[Res] = fst
  val i32x4RelaxedTruncF64x2UZeroTraverse: (Res, i32x4.RelaxedTruncF64x2UZero.type) => F[Res] = fst
  val i32x4RelaxedLaneselectTraverse: (Res, i32x4.RelaxedLaneselect.type) => F[Res] = fst
  val i32x4RelaxedDotI8x16I7x16AddSTraverse: (Res, i32x4.RelaxedDotI8x16I7x16AddS.type) => F[Res] = fst

  val i64x2ExtractLaneTraverse: (Res, i64x2.ExtractLane) => F[Res] = fst
  val i64x2ReplaceLaneTraverse: (Res, i64x2.ReplaceLane) => F[Res] = fst
  val i64x2SplatTraverse: (Res, i64x2.Splat.type) => F[Res] = fst
  val i64x2EqTraverse: (Res, i64x2.Eq.type) => F[Res] = fst
  val i64x2NeTraverse: (Res, i64x2.Ne.type) => F[Res] = fst
  val i64x2LtSTraverse: (Res, i64x2.LtS.type) => F[Res] = fst
  val i64x2GtSTraverse: (Res, i64x2.GtS.type) => F[Res] = fst
  val i64x2LeSTraverse: (Res, i64x2.LeS.type) => F[Res] = fst
  val i64x2GeSTraverse: (Res, i64x2.GeS.type) => F[Res] = fst
  val i64x2AbsTraverse: (Res, i64x2.Abs.type) => F[Res] = fst
  val i64x2NegTraverse: (Res, i64x2.Neg.type) => F[Res] = fst
  val i64x2AllTrueTraverse: (Res, i64x2.AllTrue.type) => F[Res] = fst
  val i64x2BitmaskTraverse: (Res, i64x2.Bitmask.type) => F[Res] = fst
  val i64x2ExtendLowI32x4STraverse: (Res, i64x2.ExtendLowI32x4S.type) => F[Res] = fst
  val i64x2ExtendHighI32x4STraverse: (Res, i64x2.ExtendHighI32x4S.type) => F[Res] = fst
  val i64x2ExtendLowI32x4UTraverse: (Res, i64x2.ExtendLowI32x4U.type) => F[Res] = fst
  val i64x2ExtendHighI32x4UTraverse: (Res, i64x2.ExtendHighI32x4U.type) => F[Res] = fst
  val i64x2ShlTraverse: (Res, i64x2.Shl.type) => F[Res] = fst
  val i64x2ShrSTraverse: (Res, i64x2.ShrS.type) => F[Res] = fst
  val i64x2ShrUTraverse: (Res, i64x2.ShrU.type) => F[Res] = fst
  val i64x2AddTraverse: (Res, i64x2.Add.type) => F[Res] = fst
  val i64x2SubTraverse: (Res, i64x2.Sub.type) => F[Res] = fst
  val i64x2MulTraverse: (Res, i64x2.Mul.type) => F[Res] = fst
  val i64x2ExtmulLowI32x4STraverse: (Res, i64x2.ExtmulLowI32x4S.type) => F[Res] = fst
  val i64x2ExtmulHighI32x4STraverse: (Res, i64x2.ExtmulHighI32x4S.type) => F[Res] = fst
  val i64x2ExtmulLowI32x4UTraverse: (Res, i64x2.ExtmulLowI32x4U.type) => F[Res] = fst
  val i64x2ExtmulHighI32x4UTraverse: (Res, i64x2.ExtmulHighI32x4U.type) => F[Res] = fst
  val i64x2RelaxedLaneselectTraverse: (Res, i64x2.RelaxedLaneselect.type) => F[Res] = fst

  val f32x4ExtractLaneTraverse: (Res, f32x4.ExtractLane) => F[Res] = fst
  val f32x4ReplaceLaneTraverse: (Res, f32x4.ReplaceLane) => F[Res] = fst
  val f32x4SplatTraverse: (Res, f32x4.Splat.type) => F[Res] = fst
  val f32x4EqTraverse: (Res, f32x4.Eq.type) => F[Res] = fst
  val f32x4NeTraverse: (Res, f32x4.Ne.type) => F[Res] = fst
  val f32x4LtTraverse: (Res, f32x4.Lt.type) => F[Res] = fst
  val f32x4GtTraverse: (Res, f32x4.Gt.type) => F[Res] = fst
  val f32x4LeTraverse: (Res, f32x4.Le.type) => F[Res] = fst
  val f32x4GeTraverse: (Res, f32x4.Ge.type) => F[Res] = fst
  val f32x4CeilTraverse: (Res, f32x4.Ceil.type) => F[Res] = fst
  val f32x4FloorTraverse: (Res, f32x4.Floor.type) => F[Res] = fst
  val f32x4TruncTraverse: (Res, f32x4.Trunc.type) => F[Res] = fst
  val f32x4NearestTraverse: (Res, f32x4.Nearest.type) => F[Res] = fst
  val f32x4AbsTraverse: (Res, f32x4.Abs.type) => F[Res] = fst
  val f32x4NegTraverse: (Res, f32x4.Neg.type) => F[Res] = fst
  val f32x4SqrtTraverse: (Res, f32x4.Sqrt.type) => F[Res] = fst
  val f32x4AddTraverse: (Res, f32x4.Add.type) => F[Res] = fst
  val f32x4SubTraverse: (Res, f32x4.Sub.type) => F[Res] = fst
  val f32x4MulTraverse: (Res, f32x4.Mul.type) => F[Res] = fst
  val f32x4DivTraverse: (Res, f32x4.Div.type) => F[Res] = fst
  val f32x4MinTraverse: (Res, f32x4.Min.type) => F[Res] = fst
  val f32x4MaxTraverse: (Res, f32x4.Max.type) => F[Res] = fst
  val f32x4PMinTraverse: (Res, f32x4.PMin.type) => F[Res] = fst
  val f32x4PMaxTraverse: (Res, f32x4.PMax.type) => F[Res] = fst
  val f32x4ConvertI32x4STraverse: (Res, f32x4.ConvertI32x4S.type) => F[Res] = fst
  val f32x4ConvertI32x4UTraverse: (Res, f32x4.ConvertI32x4U.type) => F[Res] = fst
  val f32x4DemoteF64x2ZeroTraverse: (Res, f32x4.DemoteF64x2Zero.type) => F[Res] = fst
  val f32x4RelaxedMaddTraverse: (Res, f32x4.RelaxedMadd.type) => F[Res] = fst
  val f32x4RelaxedNmaddTraverse: (Res, f32x4.RelaxedNmadd.type) => F[Res] = fst
  val f32x4RelaxedMinTraverse: (Res, f32x4.RelaxedMin.type) => F[Res] = fst
  val f32x4RelaxedMaxTraverse: (Res, f32x4.RelaxedMax.type) => F[Res] = fst

  val f64x2ExtractLaneTraverse: (Res, f64x2.ExtractLane) => F[Res] = fst
  val f64x2ReplaceLaneTraverse: (Res, f64x2.ReplaceLane) => F[Res] = fst
  val f64x2SplatTraverse: (Res, f64x2.Splat.type) => F[Res] = fst
  val f64x2EqTraverse: (Res, f64x2.Eq.type) => F[Res] = fst
  val f64x2NeTraverse: (Res, f64x2.Ne.type) => F[Res] = fst
  val f64x2LtTraverse: (Res, f64x2.Lt.type) => F[Res] = fst
  val f64x2GtTraverse: (Res, f64x2.Gt.type) => F[Res] = fst
  val f64x2LeTraverse: (Res, f64x2.Le.type) => F[Res] = fst
  val f64x2GeTraverse: (Res, f64x2.Ge.type) => F[Res] = fst
  val f64x2CeilTraverse: (Res, f64x2.Ceil.type) => F[Res] = fst
  val f64x2FloorTraverse: (Res, f64x2.Floor.type) => F[Res] = fst
  val f64x2TruncTraverse: (Res, f64x2.Trunc.type) => F[Res] = fst
  val f64x2NearestTraverse: (Res, f64x2.Nearest.type) => F[Res] = fst
  val f64x2AbsTraverse: (Res, f64x2.Abs.type) => F[Res] = fst
  val f64x2NegTraverse: (Res, f64x2.Neg.type) => F[Res] = fst
  val f64x2SqrtTraverse: (Res, f64x2.Sqrt.type) => F[Res] = fst
  val f64x2AddTraverse: (Res, f64x2.Add.type) => F[Res] = fst
  val f64x2SubTraverse: (Res, f64x2.Sub.type) => F[Res] = fst
  val f64x2MulTraverse: (Res, f64x2.Mul.type) => F[Res] = fst
  val f64x2DivTraverse: (Res, f64x2.Div.type) => F[Res] = fst
  val f64x2MinTraverse: (Res, f64x2.Min.type) => F[Res] = fst
  val f64x2MaxTraverse: (Res, f64x2.Max.type) => F[Res] = fst
  val f64x2PMinTraverse: (Res, f64x2.PMin.type) => F[Res] = fst
  val f64x2PMaxTraverse: (Res, f64x2.PMax.type) => F[Res] = fst
  val f64x2ConvertLowI32x4STraverse: (Res, f64x2.ConvertLowI32x4S.type) => F[Res] = fst
  val f64x2ConvertLowI32x4UTraverse: (Res, f64x2.ConvertLowI32x4U.type) => F[Res] = fst
  val f64x2PromoteLowF32x4Traverse: (Res, f64x2.PromoteLowF32x4.type) => F[Res] = fst
  val f64x2RelaxedMaddTraverse: (Res, f64x2.RelaxedMadd.type) => F[Res] = fst
  val f64x2RelaxedNmaddTraverse: (Res, f64x2.RelaxedNmadd.type) => F[Res] = fst
  val f64x2RelaxedMinTraverse: (Res, f64x2.RelaxedMin.type) => F[Res] = fst
  val f64x2RelaxedMaxTraverse: (Res, f64x2.RelaxedMax.type) => F[Res] = fst

  val dropTraverse: (Res, Drop.type) => F[Res] = fst
  val selectTraverse: (Res, Select.type) => F[Res] = fst
  val selectReturnsTraverse: (Res, SelectReturns) => F[Res] = fst
  val localGetTraverse: (Res, LocalGet) => F[Res] = fst
  val localSetTraverse: (Res, LocalSet) => F[Res] = fst
  val localTeeTraverse: (Res, LocalTee) => F[Res] = fst
  val globalGetTraverse: (Res, GlobalGet) => F[Res] = fst
  val globalSetTraverse: (Res, GlobalSet) => F[Res] = fst
  val tableGetTraverse: (Res, TableGet) => F[Res] = fst
  val tableSetTraverse: (Res, TableSet) => F[Res] = fst
  val tableSizeTraverse: (Res, TableSize) => F[Res] = fst
  val tableGrowTraverse: (Res, TableGrow) => F[Res] = fst
  val tableFillTraverse: (Res, TableFill) => F[Res] = fst
  val tableCopyTraverse: (Res, TableCopy) => F[Res] = fst
  val tableInitTraverse: (Res, TableInit) => F[Res] = fst
  val elemDropTraverse: (Res, ElemDrop) => F[Res] = fst
  val refNullTraverse: (Res, RefNull) => F[Res] = fst
  val refIsNullTraverse: (Res, RefIsNull.type) => F[Res] = fst
  val refFuncTraverse: (Res, RefFunc) => F[Res] = fst
  val refExternTraverse: (Res, RefExtern) => F[Res] = fst
  val memorySizeTraverse: (Res, MemorySize.type) => F[Res] = fst
  val memoryGrowTraverse: (Res, MemoryGrow.type) => F[Res] = fst
  val memoryFillTraverse: (Res, MemoryFill.type) => F[Res] = fst
  val memoryCopyTraverse: (Res, MemoryCopy.type) => F[Res] = fst
  val memoryInitTraverse: (Res, MemoryInit) => F[Res] = fst
  val dataDropTraverse: (Res, DataDrop) => F[Res] = fst
  val nopTraverse: (Res, Nop.type) => F[Res] = fst
  val unreachableTraverse: (Res, Unreachable.type) => F[Res] = fst
  val blockTraverse: (Res, Block) => F[Res] = fst
  val loopTraverse: (Res, Loop) => F[Res] = fst
  val ifTraverse: (Res, If) => F[Res] = fst
  val brTraverse: (Res, Br) => F[Res] = fst
  val brIfTraverse: (Res, BrIf) => F[Res] = fst
  val brTableTraverse: (Res, BrTable) => F[Res] = fst
  val returnTraverse: (Res, Return.type) => F[Res] = fst
  val callTraverse: (Res, Call) => F[Res] = fst
  val returnCallTraverse: (Res, ReturnCall) => F[Res] = fst
  val returnCallIndirectTraverse: (Res, ReturnCallIndirect) => F[Res] = fst
  val returnCallRefTraverse: (Res, ReturnCallRef) => F[Res] = fst
  val callIndirectTraverse: (Res, CallIndirect) => F[Res] = fst

  val tryTableTraverse: (Res, TryTable) => F[Res] = fst
  val throwTraverse: (Res, Throw) => F[Res] = fst
  val throwRefTraverse: (Res, ThrowRef.type) => F[Res] = fst

  val blockPrepare: (Res, Block) => F[Res] = fst
  val loopPrepare: (Res, Loop) => F[Res] = fst
  val thenPrepare: (Res, If) => F[Res] = fst
  val elsePrepare: (Res, If) => F[Res] = fst
  val tryTablePrepare: (Res, TryTable) => F[Res] = fst
  val otherPrepare: (Res, Inst) => F[Res] = fst

  final def traverse(zero: Res, inst: Inst): F[Res] = inst match {
    case inst @ AConst(_)          => constTraverse(zero, inst)
    case inst @ Unop(_)            => unopTraverse(zero, inst)
    case inst @ Binop(_)           => binopTraverse(zero, inst)
    case inst @ Testop(_)          => testopTraverse(zero, inst)
    case inst @ Relop(_)           => relopTraverse(zero, inst)
    case inst @ Convertop(_, _)    => convertopTraverse(zero, inst)
    case inst @ SatConvertop(_, _) => satConvertopTraverse(zero, inst)
    case inst @ MemoryInst(_, _)   => memoryInstTraverse(zero, inst)
    case inst @ TableInst(_)    => tableInstTraverse(zero, inst)
    case inst @ TableMiscOp(_) => tableMiscOpTraverse(zero, inst)
    case inst @ ReferenceInst(_)   => referenceInstTraverse(zero, inst)
    case Drop                      => dropTraverse(zero, Drop)
    case Select                    => selectTraverse(zero, Select)
    case inst @ SelectReturns(_)   => selectReturnsTraverse(zero, inst)
    case inst @ VarInst(_)         => varInstTraverse(zero, inst)
    case MemorySize                => memorySizeTraverse(zero, MemorySize)
    case MemoryGrow                => memoryGrowTraverse(zero, MemoryGrow)
    case MemoryFill                => memoryFillTraverse(zero, MemoryFill)
    case MemoryCopy                => memoryCopyTraverse(zero, MemoryCopy)
    case inst @ MemoryInit(_)      => memoryInitTraverse(zero, inst)
    case inst @ DataDrop(_)        => dataDropTraverse(zero, inst)
    case Nop                       => nopTraverse(zero, Nop)
    case Unreachable               => unreachableTraverse(zero, Unreachable)
    case inst @ Block(_, _)        => blockTraverse(zero, inst)
    case inst @ Loop(_, _)         => loopTraverse(zero, inst)
    case inst @ If(_, _, _)        => ifTraverse(zero, inst)
    case inst @ Br(_)              => brTraverse(zero, inst)
    case inst @ BrIf(_)            => brIfTraverse(zero, inst)
    case inst @ BrTable(_, _)      => brTableTraverse(zero, inst)
    case Return                    => returnTraverse(zero, Return)
    case inst @ Call(_)            => callTraverse(zero, inst)
    case inst @ ReturnCall(_)      => returnCallTraverse(zero, inst)
    case inst @ ReturnCallIndirect(_,_) => returnCallIndirectTraverse(zero, inst)
    case inst @ ReturnCallRef(_)   => returnCallRefTraverse(zero, inst)
    case inst @ CallIndirect(_,_)  => callIndirectTraverse(zero, inst)
    case inst @ VectorInst(_)      => vectorInstTraverse(zero, inst)
    case inst @ TryTable(_, _, _)  => tryTableTraverse(zero, inst)
    case inst @ Throw(_)           => throwTraverse(zero, inst)
    case ThrowRef                  => throwRefTraverse(zero, ThrowRef)
  }

  final def run(zero: Res, inst: Inst): F[Res] =
    inst match {
      case b @ Block(_, is) =>
        for {
          res <- blockPrepare(zero, b)
          res <- is.foldM(res)(run(_, _))
          res <- traverse(res, inst)
        } yield res
      case l @ Loop(_, is) =>
        for {
          res <- loopPrepare(zero, l)
          res <- is.foldM(res)(run(_, _))
          res <- traverse(res, inst)
        } yield res
      case i @ If(_, ts, es) =>
        for {
          res <- thenPrepare(zero, i)
          res <- ts.foldM(res)(run(_, _))
          res <- elsePrepare(res, i)
          res <- es.foldM(res)(run(_, _))
          res <- traverse(res, inst)
        } yield res
      case t @ TryTable(_, _, is) =>
        for {
          res <- tryTablePrepare(zero, t)
          res <- is.foldM(res)(run(_, _))
          res <- traverse(res, inst)
        } yield res
      case _ =>
        for {
          res <- otherPrepare(zero, inst)
          res <- traverse(res, inst)
        } yield res
    }
}
