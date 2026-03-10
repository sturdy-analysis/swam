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

import scodec.bits.BitVector
import swam.ReferenceType.FuncRef

case class Global(tpe: GlobalType, init: Expr)

sealed abstract class ElemMode

object ElemMode {
  case class Active(table: TableIdx, offset: Expr) extends ElemMode

  case class Passive() extends ElemMode

  case class Declarative() extends ElemMode
}

class Elem(val reftype: ReferenceType, val init: Seq[Expr], val mode: ElemMode)

object Elem {
  def unapply(e: Elem): Option[(ReferenceType, Seq[Expr], ElemMode)] =
    Some((e.reftype, e.init, e.mode))

  def apply(reftype: ReferenceType, init: Seq[Expr], mode: ElemMode): Elem =
    new Elem(reftype, init, mode)

  case class LegacyIndices(offset: Expr, initIdx: Vector[FuncIdx]) extends Elem(FuncRef, initIdx.map(i => Vector(RefFunc(i))), ElemMode.Active(0, offset)) {}
  case class LegacyExprs(offset: Expr, initExprs: Vector[Expr]) extends Elem(FuncRef, initExprs, ElemMode.Active(0, offset)) {}
  case class PassiveIndices(initIdx: Vector[FuncIdx]) extends Elem(FuncRef, initIdx.map(i => Vector(RefFunc(i))), ElemMode.Passive()) {}
  case class ActiveIndices(table: TableIdx, offset: Expr, initIdx: Vector[FuncIdx]) extends Elem(
    FuncRef,
    initIdx.map(i => Vector(RefFunc(i))),
    ElemMode.Active(table, offset)
  )
  case class DeclarativeIndices(initIdx: Vector[FuncIdx]) extends Elem(
    FuncRef,
    initIdx.map(i => Vector(RefFunc(i))),
    ElemMode.Declarative()
  )
  case class ActiveExprs(table: TableIdx, offset: Expr, refType: ReferenceType, initExprs: Vector[Expr]) extends Elem(
    refType,
    initExprs,
    ElemMode.Active(table, offset)
  ) {}
  case class PassiveExprs(refType: ReferenceType, initExprs: Vector[Expr]) extends Elem(refType, initExprs, ElemMode.Passive()) {}
  case class DeclarativeExprs(refType: ReferenceType, initExprs: Vector[Expr]) extends Elem(refType, initExprs, ElemMode.Declarative()) {}
}

class Data(val init: BitVector, val mode: DataMode)

object Data {
  def unapply(d: Data): Option[(BitVector, DataMode)] = Some((d.init, d.mode))

  def apply(init: BitVector, mode: DataMode): Data = new Data(init, mode)

  case class Active(memory: MemIdx, offset: Expr, initVec: BitVector) extends Data(initVec, DataMode.Active(memory, offset)) {}
  case class ActiveLegacy(offset: Expr, initVec: BitVector) extends Data(initVec, DataMode.Active(0, offset)) {}
  case class Passive(initVec: BitVector) extends Data(initVec, DataMode.Passive) {}
}

sealed abstract class DataMode

object DataMode {
  case class Active(memory: MemIdx, offset: Expr) extends DataMode
  case object Passive extends DataMode
}

sealed trait ExternalKind

object ExternalKind {
  case object Function extends ExternalKind
  case object Table extends ExternalKind
  case object Memory extends ExternalKind
  case object Global extends ExternalKind
  case object Tag extends ExternalKind
}


sealed abstract class Section(val id: Int)

object Section {
  case class Types(types: Vector[FuncType]) extends Section(1)
  case class Imports(imports: Vector[Import]) extends Section(2)
  case class Functions(functions: Vector[Int]) extends Section(3)
  case class Tables(tables: Vector[TableType]) extends Section(4)
  case class Memories(memories: Vector[MemType]) extends Section(5)
  case class Globals(globals: Vector[Global]) extends Section(6)
  case class Exports(exports: Vector[Export]) extends Section(7)
  case class Start(index: FuncIdx) extends Section(8)
  case class Elements(elements: Vector[Elem]) extends Section(9)
  case class Code(bodies: Vector[FuncBody]) extends Section(10)
  case class Datas(data: Vector[Data]) extends Section(11)
  case class DataCount(count: Int) extends Section(12)
  case class Tags(tags: Vector[TagType]) extends Section(13)

  case class Custom(name: String, payload: BitVector) extends Section(0)
}

sealed trait  Import {
  val moduleName: String
  val fieldName: String
}

object Import {

  def unapply(e: Import): Option[(String, String)] =
    Some(e.moduleName -> e.fieldName)

  case class Function(moduleName: String, fieldName: String, tpe: Int) extends Import// tpe is an index into types section of the modules that imports. ie the expected type
  case class Table(moduleName: String, fieldName: String, tpe: TableType) extends Import
  case class Memory(moduleName: String, fieldName: String, tpe: MemType) extends Import
  case class Global(moduleName: String, fieldName: String, tpe: GlobalType) extends Import
  case class Tag(moduleName: String, fieldName: String, tpe: TagType) extends Import
}

case class Export(fieldName: String, kind: ExternalKind, index: Int)

case class FuncBody(locals: Vector[LocalEntry], code: Expr)

case class LocalEntry(count: Int, tpe: ValType)
