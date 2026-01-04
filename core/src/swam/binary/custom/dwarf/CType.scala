package swam.binary.custom.dwarf

import scala.language.postfixOps

sealed trait Encoding //Represents DW_AT_Encoding enum
case object signed_char extends Encoding
case object unsigned_char extends Encoding
case object signed extends Encoding
case object unsigned extends Encoding
 //   //Chars
 //   signed_char,
 //   unsigned_char,
 //   //Integers
 //   signed,
 //   unsigned,
 //   //Boolean (_Bool in C)
 //   boolean,
 //   //Floats (including double, long double
 //   float,
 //   //Pointers
 //   address,
 //   //_Complex in C
 //   complex_float

abstract class CType
object typedef {
  type TypeRef = CType
}
import typedef._
//case class baseIntegerType(name: String, byteSize: Int, isSigned: Boolean) extends CType
//case class baseFloatType(name: String, byteSize: Int) extends CType
case class baseType(name: String, bytesize: Int, encoding: Encoding) extends CType
case class typeDef(name: String, typeRef: TypeRef) extends CType
case class arrayType(elemTypeRef: Int, subrangeTypeRef: TypeRef, subrangeVal: Int) extends CType
case class structureType(members: Seq[(String, TypeRef)]) extends CType
case class enumType(elemTypeRef: TypeRef, elems: Seq[(String, Int)]) extends CType
case class pointerType(typeRef: TypeRef) extends CType
case class constType(typeRef: TypeRef) extends CType

//maybe too niche?
case class volatileType(typeRef: TypeRef)
case class atomicType(typeRef: TypeRef) extends CType
