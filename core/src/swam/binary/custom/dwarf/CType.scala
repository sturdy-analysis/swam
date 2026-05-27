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
sealed trait CType extends CConcept {
  override def toString: String = DwarfLogging.formatCType(this)
}

case object UnknownType extends CType //is also used during construction of AST as a placeholder type to prevent infinite recursion on type cycles
case object VoidType extends CType
case class subroutineType(returnType: CType, paramTypes: Seq[CType]) extends CType
case class typeDeclaration(die: DWARFDie) extends CType //forward declarations
case class baseType(name: String, bytesize: Int, encoding: DwarfEncoding) extends CType
case class typeDef(aliasName: String, type_ : CType) extends CType
case class arrayType(elemType: CType, dimensions: Seq[(CType, ArrayCount)]) extends CType //subrangeVal is optional in case the size of the array is unknown
case class structureType(name: String, byteSize: Int, members: Seq[(String, /*offset: */ Int, CType)]) extends CType
//memberType moved directly into structureType definition because memberType does not directly exist as a Type
//case class memberType(name: String, memberLocation: Int, memberType: CType) extends CType
case class enumType(name: String, byteSize: Int, elemType: CType, elems: Seq[(String, Int)]) extends CType
case class pointerType(var type_ : CType, addressSize: Int) extends CType
case class constType(type_ : CType) extends CType
case class volatileType(type_ : CType) extends CType
case class atomicType(type_ : CType) extends CType


/**
 * Thrown when trying to compute the size of an array type that contains 
 * a dynamic element count, which requires runtime evaluation.
 */
final case class UnsupportedDynamicCountException(message: String, dwarfOperationSequence: DwarfOperationSequence) extends Exception(message)

object CType {
  /**
   * returns the size of the [[CType]] in Bytes
   * @param cType [[CType]] of which the size has to be computed
   * @return size of the [[CType]] in bytes
   */
  def getTypeSize(cType: CType): Int= cType match {
    case UnknownType => sys.error(s"unknownType has no size. $cType")
    case VoidType => sys.error("voidType has no size.") //there are no variables of type void.. only void* exists..? right?
    case subroutineType(returnType, paramTypes) => sys.error("subroutine type has no size and should only exist in combination with a pointer type")
    case typeDeclaration(die) => sys.error("cannot get size of declared type of unknown size")
    case baseType(name, bytesize, encoding) => bytesize
    case typeDef(aliasName, type_) => getTypeSize(type_)
    case arrayType(elemType, dimensions) =>
      val elemSize = getTypeSize(elemType)
      val totalElements: Int = dimensions.map { case (_, count) =>
        count match {
          case StaticCount(count) => count
          case DynamicCount(dwarfOperationSequence) => dwarfOperationSequence match {
            case Some(value) => 
              throw UnsupportedDynamicCountException(s"dynamiccount has a location ($value)", value)
            case None => sys.error("dynamiccount has no location present. this is not supported yet.")
          }
          case UnknownCount => sys.error("array has no known size")
        }
      }.product
      elemSize * totalElements
    case structureType(name, byteSize, members) => byteSize
    case enumType(name, byteSize, elemType, elems) => byteSize
    case pointerType(cType, addressSize) => addressSize
    case constType(type_) => getTypeSize(type_)
    case volatileType(type_) => getTypeSize(type_)
    case atomicType(type_) => getTypeSize(type_)
  }
}