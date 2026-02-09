package swam.binary.custom.dwarf

import swam.binary.custom.dwarf.llvm.{DWARFDie, DwarfEncoding}

sealed trait ArrayCount
case class StaticCount(count: Int) extends ArrayCount
case class DynamicCount(dwarfOperationSequence: Option[DwarfOperationSequence]) extends ArrayCount
case object UnknownCount extends ArrayCount


/**
 * AST representation of C types
 * 
 * some things might be missing (e.g.: union types)
 * 
 * baseType can vary depending on the encoding. It can be a float, integer or even complex number.
 */
abstract class CType extends CConcept

case class unknownType() extends CType //is also used during construction of AST as a placeholder type to prevent infinite recursion on type cycles
case class voidType() extends CType
case class subroutineType(returnType: CType, paramTypes: Seq[CType]) extends CType
case class typeDeclaration(die: DWARFDie) extends CType //forward declarations
case class baseType(name: String, bytesize: Int, encoding: DwarfEncoding) extends CType
case class typeDef(aliasName: String, type_ : CType) extends CType
case class arrayType(elemType: CType, dimensions: Seq[(CType, ArrayCount)]) extends CType //subrangeVal is optional in case the size of the array is unknown
case class structureType(name: String, byteSize: Int, members: Seq[(String, /*offset: */ Int, CType)]) extends CType
//memberType moved directly into structureType definition because memberType does not directly exist as a Type
//case class memberType(name: String, memberLocation: Int, memberType: CType) extends CType
case class enumType(name: String, byteSize: Int, elemType: CType, elems: Seq[(String, Int)]) extends CType
case class pointerType(type_ : CType, addressSize: Int) extends CType
case class constType(type_ : CType) extends CType
case class volatileType(type_ : CType) extends CType
case class atomicType(type_ : CType) extends CType
