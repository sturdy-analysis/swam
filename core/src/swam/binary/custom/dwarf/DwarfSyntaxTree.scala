package swam.binary.custom.dwarf

import scala.jdk.CollectionConverters._
import scala.jdk.OptionConverters.RichOptional
import swam.binary.custom.dwarf.llvm.{DWARFDie, DWARFLocationExpression, DWARFUnit, DwarfEncoding, DwarfTag}

class DwarfSyntaxTree(val globals: Seq[GlobalVariable], val functions: Seq[Subprogram], val addressSize: Int) {
  def getGlobal(name: String): Option[GlobalVariable] = {
    globals.find(globalVariable => globalVariable.name == name)
  }
  def parseLocationExpr(location: DWARFLocationExpression): OperationExpr = {
    LocationExpressionParser.parseLocationExpression(location, addressSize)
  }
  def getTypeSize(cType: CType): Int = cType match {
    case unknownType() => sys.error("unknownType has no size.")
    case voidType() => sys.error("voidType has no size.")
    case subroutineType(returnType, paramTypes) => sys.error("subroutine type has no size and should only exist in combination with a pointer type")
    case typeDeclaration(die) => sys.error("cannot get size of declared type of unknown size")
    case baseType(name, bytesize, encoding) => bytesize
    case typeDef(aliasName, type_) => getTypeSize(type_)
    case arrayType(elemType, subrangeTypeRef, subrangeVal) => subrangeVal match {
      case Some(numElements) => getTypeSize(elemType) * numElements
      case None => sys.error("array of non-constant size has unknown size.")
    }
    case structureType(name, byteSize, members) => byteSize
    case enumType(name, byteSize, elemType, elems) => byteSize
    case pointerType(cType, addressSize) => addressSize
    case constType(type_) => getTypeSize(type_)
    case volatileType(type_) => getTypeSize(type_)
    case atomicType(type_) => getTypeSize(type_)
  }
}

class DwarfTreeBuilder {
  //needed because of cyclical types (e.g. a struct containing a pointer to a struct of the same type)
  private var dieCache: Map[Long, CConcept] = Map()

  def makeAST(DWARFUnit: DWARFUnit): DwarfSyntaxTree = {
    var globals: Seq[GlobalVariable] = Nil
    var functions: Seq[Subprogram] = Nil
    val addressSize = DWARFUnit.getUnitDIE.getAddrSize
    DWARFUnit.getUnitDIE.children().forEach { die =>
      die.getTag match {
        case DwarfTag.variable =>
          if (die.getLocationAttr.size() == 1) {
            globals = globals.appended(
              GlobalVariable(
                die.getNameAttr.orElseGet(() => s"s<unknown variable name at 0x${die.getOffset.toHexString}>"),
                makeTypeGraph(die.getTypeAttr.get()),
                die.getLocationAttr.get(0)
              )
            )
            println(s"location of global variable '${die.getNameAttr.orElseGet(() => "<unknown variable name>")}': ${LocationExpressionParser.parseLocationExpression(die.getLocationAttr.get(0), addressSize)}")
          } else
            println(s"ignoring global variable ${die.getNameAttr.orElseGet(() => "<unknown variable name>")} with ${die.getLocationAttr.size()} known locations")

        case DwarfTag.subprogram =>
          die.getAbstractOrigin.toScala match {
            case Some(originDie) =>
              //TODO: store information of these types of subprogram dies...
              println("ignoring subprogram at: " + die.getOffset + " because it has abstract origin attribute")
            case None =>
              if (die.getNameAttr.isEmpty) println("function without name at: 0x" + die.getOffset.toHexString)
              val funName = die.getNameAttr.orElseGet(() => s"<unknown function name at 0x${die.getOffset.toHexString}>")
              functions = functions.appended(
                Subprogram(
                  funName,
                  makeTypeGraph(die.getTypeAttr.orElseGet(sys.error(s"Subprogram $funName at 0x${die.getOffset.toHexString} does not have a return type."))),
                  die
                    .children().asScala.toList
                    .filter(die => die.hasTag(DwarfTag.formal_parameter))
                    .map { parameterDie =>
                      //if (parameterDie.getNameAttr.isEmpty) println("unknown ParameterName at offset: 0x" + parameterDie.getOffset.toHexString)
                      FormalParameter(
                        parameterDie.getNameAttr.orElseGet(() => "<unknown parameter name>"),
                        makeTypeGraph(parameterDie.getTypeAttr.get()),
                        parameterDie.getLocationAttr.asScala.toList
                      )
                    },
                  Seq(), //TODO: add AST creation for body of subprogram (local variables, lexical blocks, etc.)
                  //TODO: handle inlined functions properly
                )
              )
          }
        case tag@_ => //println("ignoring Die with tag: " + tag)
      }
    }
    new DwarfSyntaxTree(globals, functions, addressSize)
  }

  /**
   * abstracts away from the DWARFDie Wrapper to a Scala case class Hierarchy representation for all possible Types
   * @param die describing some kind of type information.
   * @return CType "Graph" which contains all information in an easier to work with Format
   */
  private def makeTypeGraph(die: DWARFDie): CType = {
    assert(die.getTag.isTypeTag)

    val offset = die.getOffset
    //println("Die: " + die.getTag + " at: 0x" + offset.toHexString)
    dieCache.get(offset) match {
      case Some(cached) => cached match {
        case cType: CType => cType
        case _ => sys.error("expecting only DIEs containing type information in makeTypeGraph but got a die with" + die.getTag + "and offset: 0x" + offset.toHexString)
      }
      case None =>
        if (die.getDeclaration) {
          val typeDecl = typeDeclaration(die)
          dieCache = dieCache.updated(offset, typeDecl)

          return typeDecl
        }

        dieCache = dieCache.updated(offset, unknownType())
        val cType = die.getTag match {
          case DwarfTag.base_type =>
            baseType(
              die.getNameAttr.get(),
              die.getByteSizeAttr.get().toInt,
              DwarfEncoding.fromValue(die.getEncodingAttr.get().toInt)
            )
          case DwarfTag.typedef =>
            typeDef(
              die.getNameAttr.get(),
              makeTypeGraph(die.getTypeAttr.get())
            )
          case DwarfTag.array_type =>
            die.children().asScala.toList match {
              case head :: Nil =>
                arrayType(
                  makeTypeGraph(die.getTypeAttr.get()),
                  makeTypeGraph(head.getTypeAttr.get()),
                  Option(head.getCountAttr.get().toInt)
                )
              case head :: tail => sys.error("multi-dimensional arrays are not supported yet")
              case Nil => sys.error("array_type without subrange_type")
            }
          case DwarfTag.structure_type =>
            //println("structure_type offset: 0x" + die.getOffset.toHexString)
            structureType(
              die.getNameAttr.orElseGet(() => "<unknown structure_type name>"),
              die.getByteSizeAttr.get().toInt,
              die.children().asScala.toList.map { memberDie =>
                //information for member fields of structure type
                (
                  memberDie.getNameAttr.get(),
                  memberDie.getDataMemberLocation.get().toInt,
                  makeTypeGraph(memberDie.getTypeAttr.get())
                )
              }
            )
          case DwarfTag.enumeration_type =>
            enumType(
              die.getNameAttr.get(),
              die.getByteSizeAttr.get().toInt,
              makeTypeGraph(die.getTypeAttr.get()),
              die.children().asScala.toList.map { enumeratorDie =>
                (enumeratorDie.getNameAttr.get(), enumeratorDie.getConstValue.get().toInt)
              }
            )
          case DwarfTag.pointer_type =>
            die.getTypeAttr.toScala match {
              case Some(typeDie) =>
                pointerType(
                  makeTypeGraph(typeDie),
                  die.getAddrSize
                )
              case None => voidType()
            }
          case DwarfTag.subroutine_type =>
            //subroutine_type is expected to only have formal parameters as child dies
            assert(die.children.asScala.toList.forall(die => die.hasTag(DwarfTag.formal_parameter)))
            subroutineType(
              makeTypeGraph(die.getTypeAttr.get()),
              die.children().asScala.toList.map(child => makeTypeGraph(child.getTypeAttr.get()))
            )
          case DwarfTag.const_type =>
            die.getTypeAttr.toScala match {
              case Some(typeDie) =>
                constType(
                  makeTypeGraph(typeDie)
                )
              case None => voidType()
            }
          case DwarfTag.volatile_type =>
            volatileType(
              makeTypeGraph(die.getTypeAttr.get())
            )
          case DwarfTag.atomic_type =>
            atomicType(
              makeTypeGraph(die.getTypeAttr.get())
            )
          case _ => sys.error("type tag " + die.getTag + " (offset: 0x" + die.getOffset.toHexString + ") is not supported.")
        }
        dieCache = dieCache.updated(offset, cType)
        cType
    }
  }
}