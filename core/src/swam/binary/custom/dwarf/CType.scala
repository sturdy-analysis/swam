package swam.binary.custom.dwarf

import swam.binary.custom.dwarf.llvm.DwarfEncoding

abstract class CType
object fileTypeRef {
  type TypeRef = CType
  // for the abstract syntax tree typerefs should be other CTypes.
  // this will cause duplicates being stored in memory

  // alternative make TypeRef an Integer representing the offset which can be used as a key in a HashMap to find
  // the specified DwarfDie
}
import fileTypeRef._

case class baseType(name: String, bytesize: Int, encoding: DwarfEncoding) extends CType
case class typeDef(aliasName: String, typeRef: TypeRef) extends CType
case class arrayType(elemTypeRef: TypeRef, subrangeTypeRef: TypeRef, subrangeVal: Option[Int]) extends CType //subrangeVal is optional in case the size of the array is unknown
case class structureType(name: String, byteSize: Int, members: Seq[memberType]) extends CType
case class memberType(name: String, memberLocation: Int, memberType: TypeRef) extends CType
case class enumType(name: String, byteSize: Int, elemTypeRef: TypeRef, elems: Seq[(String, Int)]) extends CType
case class pointerType(typeRef: TypeRef) extends CType
case class constType(typeRef: TypeRef) extends CType
case class volatileType(typeRef: TypeRef) extends CType
case class atomicType(typeRef: TypeRef) extends CType
