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
import scodec.Codec
import scodec.bits._
import scodec.codecs._

object WasmCodec extends InstCodec {

  def strictVariableSizeBytes[A](sizeCodec: Codec[Int], valueCodec: Codec[A]): Codec[A] = {
    variableSizeBytes(sizeCodec, bytes).exmap(
      { bv =>
        valueCodec.decode(bv.bits) match {
          case Attempt.Successful(DecodeResult(vec, rest)) if rest.isEmpty =>
            Attempt.successful(vec)
          case Attempt.Successful(_) =>
            Attempt.failure(Err("variableSizeBytes has trailing bytes"))
          case Attempt.Failure(err) =>
            Attempt.failure(err)
        }
      },
      { vec =>
        valueCodec.encode(vec).map(_.bytes)
      }
    )
  }

  val externalKind: Codec[ExternalKind] =
    mappedEnum(byte,
      Map[ExternalKind, Byte](ExternalKind.Function -> 0,
        ExternalKind.Table -> 1,
        ExternalKind.Memory -> 2,
        ExternalKind.Global -> 3))

  val types: Codec[Vector[FuncType]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, funcType))

  val importEntry: Codec[String ~ String ~ Import] =
    (("module" | strictVariableSizeBytes(varuint32, utf8)) ~
      ("field" | strictVariableSizeBytes(varuint32, utf8))).flatZip {
      case (module, field) =>
        discriminated[Import]
          .by(externalKind)
          .|(ExternalKind.Function) { case Import.Function(_, _, tpe) => tpe }(Import.Function(module, field, _))(
            varuint32
          )
          .|(ExternalKind.Table) { case Import.Table(_, _, tpe) => tpe }(Import.Table(module, field, _))(tableType)
          .|(ExternalKind.Memory) { case Import.Memory(_, _, tpe) => tpe }(Import.Memory(module, field, _))(memoryType)
          .|(ExternalKind.Global) { case Import.Global(_, _, tpe) => tpe }(Import.Global(module, field, _))(globalType)
    }

  val imports: Codec[Vector[Import]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, importEntry.xmap({
      case (_, e) => e
    }, { case e@Import(mod, fld) => ((mod, fld), e) })))

  val functions: Codec[Vector[Int]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, varuint32))

  val tables: Codec[Vector[TableType]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, tableType))

  val mems: Codec[Vector[MemType]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, memoryType))

  val globalVariable: Codec[Global] =
    (globalType :: expr).as[Global]

  val globals: Codec[Vector[Global]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, globalVariable))

  val legacyElemIdx: Codec[(Expr, Vector[FuncIdx])] =
    (("offset" | expr) ::
      ("elems" | vectorOfN(varuint32, varuint32))).as[(Expr, Vector[FuncIdx])]

  val legacyElemExpr: Codec[(Expr, Vector[Expr])] =
    (("offset" | expr) ::
      ("elems" | vectorOfN(varuint32, expr))).as[(Expr, Vector[Expr])]

  val passiveElemIdx: Codec[Vector[FuncIdx]] =
    (constant(0x00) ~> ("elems" | vectorOfN(varuint32, varuint32))).as[Vector[FuncIdx]]

  val activeElemIdx: Codec[(TableIdx, Expr, Vector[FuncIdx])] =
    (("table" | varuint32) ::
      ("offset" | expr) ::
      (constant(0x00)) ~>
        ("elems" | vectorOfN(varuint32, varuint32))).as[(TableIdx, Expr, Vector[FuncIdx])]

  val declarativeElemIdx: Codec[Vector[FuncIdx]] =
    (constant(0x00) ~> ("elems" | vectorOfN(varuint32, varuint32))).as[Vector[FuncIdx]]

  val passiveElemExpr: Codec[(ReferenceType, Vector[Expr])] =
    (referenceType :: ("elems" | vectorOfN(varuint32, expr))).as[(ReferenceType, Vector[Expr])]

  val activeElemExpr: Codec[(TableIdx, Expr, ReferenceType, Vector[Expr])] =
    (("table" | varuint32) ::
      ("offset" | expr) ::
      (referenceType) ::
      ("elems" | vectorOfN(varuint32, expr))).as[(TableIdx, Expr, ReferenceType, Vector[Expr])]

  val declarativeElemExpr: Codec[(ReferenceType, Vector[Expr])] =
    (referenceType :: ("elems" | vectorOfN(varuint32, expr))).as[(ReferenceType, Vector[Expr])]


  val elemVector: Codec[Vector[Elem]] =
    vectorOfN(varuint32,
      discriminated[Elem]
        .by(varuint32)
        .|(0) { case l: Elem.LegacyIndices => (l.offset, l.initIdx) }(Elem.LegacyIndices.apply)(legacyElemIdx)
        .|(1) { case p: Elem.PassiveIndices => p.initIdx }(Elem.PassiveIndices.apply)(passiveElemIdx)
        .|(2) { case a: Elem.ActiveIndices => (a.table, a.offset, a.initIdx) }(Function.tupled(Elem.ActiveIndices.apply))(activeElemIdx)
        .|(3) { case d: Elem.DeclarativeIndices => d.initIdx }(Elem.DeclarativeIndices.apply)(declarativeElemIdx)
        .|(4) { case l: Elem.LegacyExprs => (l.offset, l.initExprs) }(Elem.LegacyExprs.apply)(legacyElemExpr)
        .|(5) { case a: Elem.PassiveExprs => (a.reftype, a.initExprs) }(Elem.PassiveExprs.apply)(passiveElemExpr)
        .|(6) { case a: Elem.ActiveExprs => (a.table, a.offset, a.reftype, a.initExprs) }(Function.tupled(Elem.ActiveExprs.apply))(activeElemExpr)
        .|(7) { case d: Elem.DeclarativeExprs => (d.reftype, d.initExprs) }(Elem.DeclarativeExprs.apply)(declarativeElemExpr)
    )

  val elemSec: Codec[Vector[Elem]] =
    strictVariableSizeBytes(varuint32, elemVector)

  val dataActiveLegacy: Codec[(Expr, BitVector)] =
    (("offset" | expr) ::
      ("data" | strictVariableSizeBytes(varuint32, scodec.codecs.bits))).as[(Expr, BitVector)]

  val dataActive: Codec[(MemIdx, Expr, BitVector)] =
    (("memory" | varuint32) ::
      ("offset" | expr) ::
      ("data" | strictVariableSizeBytes(varuint32, scodec.codecs.bits))).as[(MemIdx, Expr, BitVector)]

  val dataPassive: Codec[BitVector] =
    ("data" | strictVariableSizeBytes(varuint32, scodec.codecs.bits)).as[BitVector]

  val dataSec: Codec[Vector[Data]] =
    strictVariableSizeBytes(varuint32, vectorOfN(varuint32,
      discriminated[Data]
        .by(varuint32)
        .|(0) { case a: Data.ActiveLegacy => (a.offset, a.init) }(Data.ActiveLegacy.apply)(dataActiveLegacy)
        .|(1) { case p: Data.Passive => p.init }(Data.Passive.apply)(dataPassive)
        .|(2) { case a: Data.Active => (a.memory, a.offset, a.init) }(Function.tupled(Data.Active.apply))(dataActive)
    ))

  val dataCount: Codec[Int] =
    strictVariableSizeBytes(varuint32, varuint32)

  val start: Codec[FuncIdx] =
    strictVariableSizeBytes(varuint32, varuint32)

  val localEntry: Codec[LocalEntry] =
    (varuint32 :: valType).as[LocalEntry]

  val funcBody: Codec[FuncBody] =
    strictVariableSizeBytes(varuint32,
      (("locals" | vectorOfN(varuint32, localEntry)) ::
        ("code" | expr)).as[FuncBody])

  val code: Codec[Vector[FuncBody]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, funcBody))

  val exportEntry: Codec[Export] =
    (("field" | strictVariableSizeBytes(varuint32, utf8)) ::
      ("kind" | externalKind) ::
      ("index" | varuint32)).as[Export]

  val exports: Codec[Vector[Export]] =
    strictVariableSizeBytes(varuint32, vectorWithN(varuint32, exportEntry))

  val custom: Codec[(String, BitVector)] =
    strictVariableSizeBytes(varuint32,
      ("name" | strictVariableSizeBytes(varuint32, utf8)) ~
        ("payload" | scodec.codecs.bits))

  val section =
    discriminated[Section]
      .by(varuint7)
      .|(0) { case Section.Custom(name, payload) => (name, payload) }(Section.Custom.tupled)(custom)
      .|(1) { case Section.Types(types) => types }(Section.Types)(types)
      .|(2) { case Section.Imports(imports) => imports }(Section.Imports)(imports)
      .|(3) { case Section.Functions(functions) => functions }(Section.Functions)(functions)
      .|(4) { case Section.Tables(tables) => tables }(Section.Tables)(tables)
      .|(5) { case Section.Memories(mems) => mems }(Section.Memories)(mems)
      .|(6) { case Section.Globals(globals) => globals }(Section.Globals)(globals)
      .|(7) { case Section.Exports(exports) => exports }(Section.Exports)(exports)
      .|(8) { case Section.Start(start) => start }(Section.Start)(start)
      .|(9) { case Section.Elements(elem) => elem }(Section.Elements)(elemSec)
      .|(10) { case Section.Code(code) => code }(Section.Code)(code)
      .|(11) { case Section.Datas(data) => data }(Section.Datas)(dataSec)
      .|(12) { case Section.DataCount(count) => count }(Section.DataCount)(dataCount)
}
