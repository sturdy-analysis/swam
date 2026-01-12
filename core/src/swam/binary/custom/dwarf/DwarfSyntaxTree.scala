package swam.binary.custom.dwarf

import scala.jdk.CollectionConverters._
import swam.binary.custom.dwarf.llvm.{DWARFDie, DWARFUnit, DwarfEncoding, DwarfTag}

case class DwarfSyntaxTree(globals: Seq[GlobalVariable], functions: Seq[Subprogram])

object DwarfTreeBuilder {
  var dieCache: Map[Long, CType] = Map()

  def makeAST(DWARFUnit: DWARFUnit): DwarfSyntaxTree = {
    var globals: Seq[GlobalVariable] = Nil
    var functions: Seq[Subprogram] = Nil

    DWARFUnit.getUnitDIE.children().forEach { die =>
      die.getTag match {
        case DwarfTag.variable =>
          if (die.getLocationAttr.size() == 1) {
            globals = globals.appended(
              GlobalVariable(
                die.getNameAttr.orElseGet(() => "<unknown variable name>"),
                makeTypeAST(die.getTypeAttr.get()),
                die.getLocationAttr.get(0)
              )
            )
            println(LocationExpressionParser.parseLocationExpression(die.getLocationAttr.get(0), die.getAddrSize))
          } else
            println(s"ignoring variable ${die.getNameAttr.orElseGet(() => "<unknown variable name>")} with ${die.getLocationAttr.size()} known locations")

        case DwarfTag.subprogram =>
        //TODO: handle inlined subprograms with DW_AT_inlined: (true)

          if (die.getNameAttr.isEmpty) println("function without name at: 0x" + die.getOffset.toHexString)
          functions = functions.appended(
            Subprogram(
              die.getNameAttr.orElseGet(() => "<unknown function name>"),
              die
                .children().asScala.toList
                .filter(die => die.hasTag(DwarfTag.formal_parameter))
                .map { parameterDie =>
                  if (parameterDie.getNameAttr.isEmpty) println("unknown paramname at offset: 0x" + parameterDie.getOffset.toHexString)
                  FormalParameter(
                    parameterDie.getNameAttr.orElseGet(() => "<unknown parameter name>"),
                    makeTypeAST(parameterDie.getTypeAttr.get()),
                    parameterDie.getLocationAttr.asScala.toList
                  )
                },
              Seq(), //TODO: add AST creation for body of subprogram (local variables, lexical blocks, etc.)
              isInline = false
            )
          )
        case tag@_ => //println("ignoring Die with tag: " + tag)
      }
    }
    DwarfSyntaxTree(globals, functions)
  }

  def makeTypeAST(die: DWARFDie): CType = {
    assert(die.getTag.isTypeTag)

    val offset = die.getOffset
    dieCache.get(offset) match {
      case Some(cached) => cached
      case None =>
        dieCache = dieCache.updated(offset, UnknownType())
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
              makeTypeAST(die.getTypeAttr.get())
            )
          case DwarfTag.array_type =>
            die.children().asScala.toList match {
              case head :: Nil =>
                arrayType(
                  makeTypeAST(die.getTypeAttr.get()),
                  makeTypeAST(head.getTypeAttr.get()),
                  Option(head.getCountAttr.get().toInt)
                )
              case head :: tail => sys.error("multi-dimensional arrays are not supported yet")
              case Nil => sys.error("array_type without subrange_type")
            }
          case DwarfTag.structure_type =>
            println("0x" + die.getOffset.toHexString)
            structureType(
              die.getNameAttr.orElseGet(() => "<unknown structure_type name>"),
              die.getByteSizeAttr.get().toInt,
              die.children().asScala.toList.map { memberDie =>
                //information for member fields of structure type
                (
                  memberDie.getNameAttr.get(),
                  memberDie.getDataMemberLocation.get().toInt,
                  makeTypeAST(memberDie.getTypeAttr.get())
                )
              }
            )
          case DwarfTag.enumeration_type =>
            enumType(
              die.getNameAttr.get(),
              die.getByteSizeAttr.get().toInt,
              makeTypeAST(die.getTypeAttr.get()),
              die.children().asScala.toList.map { enumeratorDie =>
                (enumeratorDie.getNameAttr.get(), enumeratorDie.getConstValue.get().toInt)
              }
            )
          case DwarfTag.pointer_type =>
            pointerType(
              makeTypeAST(die.getTypeAttr.get())
            )
          case DwarfTag.const_type =>
            constType(
              makeTypeAST(die.getTypeAttr.get())
            )
          case DwarfTag.volatile_type =>
            volatileType(
              makeTypeAST(die.getTypeAttr.get())
            )
          case DwarfTag.atomic_type =>
            atomicType(
              makeTypeAST(die.getTypeAttr.get())
            )
          case _ => sys.error("type tag " + die.getTag + " is not supported.")
        }
        dieCache = dieCache.updated(offset, cType)
        cType
    }
  }
}