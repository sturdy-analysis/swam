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

object ModuleParsers {

  import Lexical._
  import Instructions._
  import Types._

  private def `type`[_: P]: P[Seq[Type]] =
    P((Index ~ word("type") ~/ id.? ~ functype ~ ")").map {
      case (idx, id, (p, tpe)) => Seq(Type(makeId(id), p, tpe)(idx))
    })

  private def importdesc[_: P]: P[ImportDesc] =
    P(
      ("(" ~ Index ~ ((word("func") ~/ id.?.map(makeId(_)) ~ typeuse)
        .map((ImportDesc.Func.apply _).tupled)
        | (word("table") ~/ id.?.map(makeId(_)) ~ tabletype)
          .map((ImportDesc.Table.apply _).tupled)
        | (word("memory") ~/ id.?.map(makeId(_)) ~ memtype)
          .map((ImportDesc.Memory.apply _).tupled)
        | (word("global") ~/ id.?.map(makeId(_)) ~ globaltype)
          .map((ImportDesc.Global.apply _).tupled)
        | (word("tag") ~/ id.?.map(makeId(_)) ~ typeuse)
          .map((ImportDesc.Tag.apply _).tupled))).map {
            case (idx, d) => d(idx)
          } ~ ")")

  private def `import`[_: P]: P[Seq[Import]] =
    P((Index ~ word("import") ~/ string ~ string ~ importdesc ~ ")").map {
      case (idx, mod, name, desc) => Seq(Import(mod, name, desc)(idx))
    })

  private def locals[_: P]: P[Seq[Local]] =
    P(
      ("(" ~ Index ~ word("local") ~/ ((id ~/ valtype).map {
        case (id, tpe) => Seq(Local(SomeId(id), tpe) _)
      }
        | valtype.rep.map(_.map(Local(NoId, _) _))) ~ ")").rep
        .map(_.flatMap {
          case (idx, fs) => fs.map(_(idx))
        }))

  private def inlineexport[_: P]: P[String] =
    P("(" ~ word("export") ~/ string ~ ")")

  private def tag[_: P]: P[Seq[Field]] =
    P((Index ~ word("tag") ~/ id.? ~ 
      (("(" ~ word("import") ~/ string ~ string ~ ")" ~ typeuse).map {
        case (name1, name2, tpe) =>
          (idx: Int, id: Option[String]) => {
            val id1 = makeId(id)
            Seq(Import(name1, name2, ImportDesc.Tag(id1, tpe)(idx))(idx))
          }
      }
      | (inlineexport.rep ~ typeuse).map { 
        case (exports, tpe) =>
          (idx: Int, id: Option[String]) => {
            val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
            exports.map(name => Export(name, ExportDesc.Tag(Right(id1))(idx))(idx)) :+ 
              unresolved.Tag(id1, tpe)(idx)
          }
    }) ~ ")").map { case (idx, id, f) => f(idx, id) })

  private def function[_: P]: P[Seq[Field]] =
    P(
      (Index ~ word("func") ~/ id.? ~ inlineexport.rep ~ (NoCut(typeuse ~ locals ~ instrs)
        .map {
          case (tu, locals, instrs) =>
            (idx: Int, id: Option[String], exports: Seq[String]) => {
              val id1 =
                if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
              exports.map(Export(_, ExportDesc.Func(Right(id1))(idx))(idx)) :+ Function(id1, tu, locals, instrs)(idx)
            }
        }
        | ("(" ~ word("import") ~/ string ~ string ~ ")" ~ typeuse).map {
          case (name1, name2, tu) =>
            (idx: Int, id: Option[String], exports: Seq[String]) => {
              val id1 =
                if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
              exports
                .map(Export(_, ExportDesc.Func(Right(id1))(idx))(idx)) ++ Seq(
                Import(name1, name2, ImportDesc.Func(id1, tu)(idx))(idx))
            }
        }) ~ ")").map {
        case (idx, id, exports, f) => f(idx, id, exports)})

  private def table[_: P]: P[Seq[Field]] =
    P((Index ~ word("table") ~/ id.? ~ inlineexport.rep ~ (tabletype.map {
      case (tpe) =>
        (idx: Int, id: Option[String], exports: Seq[String]) => {
          val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
          exports
            .map(Export(_, ExportDesc.Table(Right(id1))(idx))(idx)) :+ Table(id1, tpe)(idx)
        }
    }
      | (referencetype ~ "(" ~ word("elem") ~/ ( elemExpr.rep(1).map(Left(_)) | index.rep.map(Right(_))) ~ ")").map {
        case (tpe, Left(funcs)) =>
          (idx: Int, tabId: Option[String], exports: Seq[String]) => {
            val id1 = if (exports.isEmpty) makeId(tabId) else idOrFresh(tabId, idx)
            val elemId = FreshId(idx)
            exports
              .map(Export(_, ExportDesc.Table(Right(id1))(idx))(idx)) ++ Seq(
              Table(id1, TableType(tpe, Limits(funcs.size, Some(funcs.size))))(idx),
              Elem(elemId, tpe, funcs, ElemMode.Active(Right(id1), Seq(i32.Const(0)(idx))))(idx))
          }
        case (tpe, Right(funcs)) =>
          (idx: Int, tabId: Option[String], exports: Seq[String]) => {
            val id1 = if (exports.isEmpty) makeId(tabId) else idOrFresh(tabId, idx)
            val elemId = FreshId(idx)
            exports
              .map(Export(_, ExportDesc.Table(Right(id1))(idx))(idx)) ++ Seq(
              Table(id1, TableType(tpe, Limits(funcs.size, Some(funcs.size))))(idx),
              Elem(elemId, tpe, funcs.map(i => Seq(RefFunc(i)(idx))), ElemMode.Active(Right(id1), Seq(i32.Const(0)(idx))))(idx)
            )
          }
      }
      | ("(" ~ word("import") ~/ string ~ string ~ ")" ~ tabletype).map {
        case (name1, name2, tpe) =>
          (idx: Int, id: Option[String], exports: Seq[String]) => {
            val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
            exports.map(Export(_, ExportDesc.Table(Right(id1))(idx))(idx)) :+
              Import(name1, name2, ImportDesc.Table(id1, tpe)(idx))(idx)
          }
      }) ~ ")").map { case (idx, id, exports, f) => f(idx, id, exports) })

  private def memory[_: P]: P[Seq[Field]] =
    P(
      (Index ~ word("memory") ~/ id.? ~ inlineexport.rep ~ (memtype.map {
        tpe => (idx: Int, id: Option[String], exports: Seq[String]) =>
          {
            val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
            exports
              .map(Export(_, ExportDesc.Memory(Right(id1))(idx))(idx)) :+ Memory(id1, tpe)(idx)
          }
      }
      // format: off
      | ("(" ~ word("data") ~/ bstring.rep.map(_.flatten.toArray) ~ ")").map {
        ds => (idx: Int, id: Option[String], exports: Seq[String]) =>
          {
            val m = math.ceil(ds.length.toDouble / 65536).toInt
            val id1 = idOrFresh(id, idx)
            exports
              .map(Export(_, ExportDesc.Memory(Right(id1))(idx))(idx)) ++ Seq(Memory(id1, MemType(Limits(m, m)))(idx),
                                                                              Data(FreshId(idx), ds, DataMode.Active(Right(id1), Seq(i32.Const(0)(idx))))(idx))
          }
      }
      // format: off
      | ("(" ~ word("import") ~/ string ~ string ~ ")" ~ memtype).map {
        case (name1, name2, tpe) =>
          (idx: Int, id: Option[String], exports: Seq[String]) => {
            val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
            val imp = Import(name1, name2, ImportDesc.Memory(id1, tpe)(idx))(idx)
            exports.map(Export(_, ExportDesc.Memory(Right(id1))(idx))(idx)) :+ imp
          }
      }) ~ ")").map { case (idx, id, exports, f) => f(idx, id, exports) })

  private def global[_: P]: P[Seq[Field]] =
    P((Index ~ word("global") ~/ id.? ~ inlineexport.rep ~ ((globaltype ~ expr)
      .map {
        case (tpe, e) =>
          (idx: Int, id: Option[String], exports: Seq[String]) => {
            val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
            exports
              .map(Export(_, ExportDesc.Global(Right(id1))(idx))(idx)) :+ Global(id1, tpe, e)(idx)
          }
      }
      | ("(" ~ word("import") ~/ string ~ string ~ ")" ~ globaltype).map {
        case (name1, name2, tpe) =>
          (idx: Int, id: Option[String], exports: Seq[String]) =>
            val id1 = if (exports.isEmpty) makeId(id) else idOrFresh(id, idx)
            exports
              .map(Export(_, ExportDesc.Global(Right(id1))(idx))(idx)) :+ Import(name1,
                                                                                 name2,
                                                                                 ImportDesc.Global(id1, tpe)(idx))(idx)
      }) ~ ")").map { case (idx, id, exports, f) => f(idx, id, exports) })

  private def exportdesc[_: P]: P[ExportDesc] =
    P(
      "(" ~ (Index ~ ((word("func") ~/ index.map(ExportDesc.Func.apply))
        | (word("table") ~/ index.map(ExportDesc.Table.apply))
        | (word("memory") ~/ index.map(ExportDesc.Memory.apply))
        | (word("global") ~/ index.map(ExportDesc.Global.apply))
        | (word("tag") ~/ index.map(ExportDesc.Tag.apply))))
        .map { case (idx, e) => e(idx) } ~ ")")

  private def export[_: P]: P[Seq[Export]] =
    P((Index ~ word("export") ~/ string ~ exportdesc ~ ")").map {
      case (idx, name, desc) => Seq(Export(name, desc)(idx))
    })

  private def start[_: P]: P[Seq[StartFunc]] =
    P((Index ~ word("start") ~/ index ~ ")").map {
      case (idx, f) => Seq(StartFunc(f)(idx))
    })

  private def elem[_:P]: P[Seq[Elem]] = {
    elemActive | elemPassive | elemDeclarative
  }

  def elemPassive[_: P]: P[Seq[Elem]] = {
    P((Index ~ word("elem") ~ id.? ~ ((referencetype ~ elemExpr.rep).map(Left(_)) | (referencetype ~ Pass(Seq.empty[Expr])).map(Left(_)) | (word("func") ~ index.rep).map(Right(_))) ~ ")").map {
      case (idx, id, Left((tpe, funcs))) =>
        val id1 = idOrFresh(id, idx)
        Seq(Elem(id1, tpe, funcs, ElemMode.Passive())(idx))
      case (idx, id, Right(funcs)) =>
        val id1 = idOrFresh(id, idx)
        Seq(Elem(id1, ReferenceType.FuncRef, funcs.map(i => Seq(RefFunc(i)(idx))), ElemMode.Passive())(idx))
    })
  }

  def elemActive[_: P]: P[Seq[Elem]] = {
    P((Index ~ word("elem") ~ id.? ~ (("(" ~ word("table") ~ index ~ ")") | index).? ~ "(" ~ word("offset").? ~ expr ~ ")" ~/
      ((referencetype ~ elemExpr.rep).map(Left(_)) | (word("func").? ~ index.rep).map(Right(_))) ~ ")").map {
      case (idx, id, tab, offset, Left((tpe, funcs))) =>
        val id1 = idOrFresh(id, idx)
        Seq(Elem(id1, tpe, funcs, ElemMode.Active(tab.getOrElse(Left(0)), offset))(idx))
      case (idx, id, tab, offset, Right(funcs)) => // legacy elem
        val id1 = idOrFresh(id, idx)
        Seq(Elem(id1, ReferenceType.FuncRef, funcs.map(i => Seq(RefFunc(i)(idx))), ElemMode.Active(tab.getOrElse(Left(0)), offset))(idx))
    })
  }


  def elemDeclarative[_: P]: P[Seq[Elem]] = {
    P((Index ~ word("elem") ~ id.? ~ word("declare") ~/ ((referencetype ~ elemExpr.rep).map(Left(_)) | (word("func") ~ index.rep).map(Right(_))) ~ ")").map {
      case (idx, id, Left((tpe, funcs))) =>
        val id1 = idOrFresh(id, idx)
        Seq(Elem(id1, tpe, funcs, ElemMode.Declarative())(idx))
      case (idx, id, Right(funcs)) => // legacy elem
        val id1 = idOrFresh(id, idx)
        Seq(Elem(id1, ReferenceType.FuncRef, funcs.map(i => Seq(RefFunc(i)(idx))), ElemMode.Declarative())(idx))
    })
  }

  private def data[_: P]: P[Seq[Data]] =
    dataActive | dataPassive

  private def dataPassive[_: P]: P[Seq[Data]] =
    P((Index ~ word("data") ~ id.? ~ bstring.rep.map(_.flatten.toArray) ~ ")")).map {
      case (idx, id, b) =>
        val id1 = idOrFresh(id, idx)
        Seq(Data(id1, b, DataMode.Passive())(idx))
    }

  private def dataActive[_: P]: P[Seq[Data]] =
    P((Index ~ word("data") ~ id.? ~ (("(" ~ word("memory") ~ index ~ ")") | index).? ~ "(" ~ word("offset").? ~ expr ~ ")" ~ bstring.rep.map(_.flatten.toArray) ~ ")")).map {
      case (idx, id, memIdx, offset, b) =>
        val id1 = idOrFresh(id, idx)
        Seq(Data(id1, b, DataMode.Active(memIdx.getOrElse(Left(0)), offset))(idx))
    }


  private def field[_: P]: P[Seq[Field]] =
    P("(" ~ (`type` | `import` | function | table | memory | global | export | start | elem | data | tag))

  def fields[_: P]: P[Seq[Field]] =
    P(field.rep.map(_.flatten))

  def module[_: P]: P[Module] =
    P(
      (("(" ~ Index ~ word("module") ~/ id.? ~ fields ~ ")")
        | Index ~ Pass(None) ~ field.rep(1).map(_.flatten)).map {
        case (idx, id, flds) => Module(makeId(id), flds)(idx)
      })

  def file[_: P]: P[Module] =
    P(ws ~ module ~ ws ~ End)

  private def idOrFresh(id: Option[String], idx: Int): Id =
    id match {
      case Some(id) => SomeId(id)
      case None     => FreshId(idx)
    }

  private def makeId(id: Option[String]): Id =
    id match {
      case Some(id) => SomeId(id)
      case None     => NoId
    }

}
