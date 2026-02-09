package swam.binary.custom.dwarf

import scala.jdk.CollectionConverters._
import scala.jdk.OptionConverters.RichOptional
import swam.binary.custom.dwarf.llvm.{DWARFDie, DWARFLocationExpression, DWARFUnit, DwarfAttr, DwarfEncoding, DwarfInlined, DwarfTag}

/**
 * represents a fully parsed dwarf context.
 * @param globals contains all GlobalVariables that exist. Can be used to get their location and type
 * @param functions contains all Functions that exist. Can be used to get the return type, parameters' types and some
 *                  information about the body of the function: loops, lexical blocks, variables, etc..
 * @param addressSize the size of a pointer. This is needed since the expected input length of some dwarf expressions
 *                    depends on the size of an address.
 */
class DwarfSyntaxTree(val globals: Seq[GlobalVariable], val functions: Seq[FunctionConcept], val addressSize: Int) {
  /**
   * returns a [[GlobalVariable]] object iff the [[DwarfSyntaxTree]] contains a variable with a matching name
   * @param name of the variable to be returned
   * @return [[GlobalVariable]] Object containing the [[DWARFLocationExpression]] and [[CType]] of the variable
   */
  def getGlobal(name: String): Option[GlobalVariable] = {
    globals.find(globalVariable => globalVariable.name == name)
  }

  /**
   *
   */

  def getFunction(name: String): Option[Subprogram] = {
    val result = functions.find {
      case func@Subprogram(subprogramName, frameBase, returnType, parameters, body) =>
        if (subprogramName == name) {
          true
        } else {
          false
        }
      case _ => false
    }
    result match {
      case Some(value) => value match {
        case subprogram: Subprogram => Some(subprogram)
        case _ =>
          sys.error(s"expected normal subprogram for getFunction but got $value instead")
      }
      case None => None
    }
  }

  /**
   * parses the given [[DWARFLocationExpression]]
   *
   * @param location [[DWARFLocationExpression]] to be parsed
   * @return [[DWARFLocationExpression]] parsed according to the stored [[addressSize]]
   */
  //def parseLocationExpr(location: DWARFLocationExpression): DwarfOperationSequence = {
  //  LocationExpressionParser.parseLocationExpression(location, addressSize)
  //}

  /**
   * returns the size of the [[CType]] in Bytes
   * @param cType [[CType]] of which the size has to be computed
   * @return size of the [[CType]] in bytes
   */
  def getTypeSize(cType: CType): Int = cType match {
    case unknownType() => sys.error("unknownType has no size.")
    case voidType() => sys.error("voidType has no size.") //there are no variables of type void.. only void* exists..? right?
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
            case Some(value) => sys.error(s"dynamiccount has a location ($value). this is not supported yet")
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

/**
 * creates a [[DwarfSyntaxTree]] Object from the lower level DwarfDie API. Does some memory optimization to only store
 * an object representing a dwarfdie once. eg: two variables have the same type then the type object would normally be
 * created twice. Instead, a [[dieCache]] is used to check if the [[CConcept]] object already has been created before
 */
class DwarfTreeBuilder {
  //needed because of cyclical types (e.g. a struct containing a pointer to a struct of the same type)
  private var dieCache: Map[Long, CConcept] = Map()

  def makeAST(DWARFUnit: DWARFUnit): DwarfSyntaxTree = {
    val addressSize = DWARFUnit.getUnitDIE.getAddrSize

    var globals: Seq[GlobalVariable] = Nil
    var functions: Seq[FunctionConcept] = Nil

    DWARFUnit.getUnitDIE.children().forEach { die =>
      val offset = die.getOffset

      die.getTag match {
        case DwarfTag.variable =>
          val variableName = die.getNameAttr.toScala.getOrElse(s"<unknown variable name at 0x${offset.toHexString}>")
          val locExprs = die.getLocationAttr.asScala.toList
          if (locExprs.length == 1) {
            val locExpr = locExprs.head
            val parsedLocation = DwarfOperationExprParser.parseLocationExpression(locExpr, addressSize)
            globals = globals.appended(
              GlobalVariable(
                die.getNameAttr.toScala.getOrElse(variableName),
                makeTypeGraph(die.getTypeAttr.get()),
                parsedLocation
              )
            )
            //println(s"location of global variable '$variableName': ${LocationExpressionParser.parseLocationExpression(die.getLocationAttr.get(0), addressSize)}")
          } else {
            println(s"ignoring global variable $variableName with ${die.getLocationAttr.size()} known locations")
          }
        case DwarfTag.subprogram =>
          die.getInlinedAttr.toScala match {
            case Some(value) => value match {
              case DwarfInlined.DW_INL_inlined => // do nothing if the function is inlined since it will be parsed and cached once an inlined Instance is parsed (usually contained in the body of some other function)
              case _ => sys.error(s"unsupported inlined enum value inside die at: 0x${offset.toHexString}")
            }
            case None =>
              die.getAbstractOrigin.toScala match {
                case Some(originDie) =>
                  val originSubprogram = getCachedOrMakeSubprogramSignature(originDie) //parse the abstract origin of the subprogram
                  val frame_base = die
                    .getFrameBase
                    .toScala
                    .map(DwarfOperationExprParser.parseLocationExpression(_, addressSize))
                    .getOrElse(sys.error(s"subprogram at 0x${offset.toHexString} did not have a frame_base present"))

                  functions = functions.appended(
                    SubprogramInstance(
                      originSubprogram,
                      frame_base,
                      die.children()
                        .asScala
                        .toList
                        .filter(die => die.hasTag(DwarfTag.formal_parameter))
                        .map { parameterDie =>
                          val locExprs = parameterDie.getLocationAttr.asScala.toList
                          val parsedLocExprs = locExprs.map(DwarfOperationExprParser.parseLocationExpression(_, addressSize))
                          //nevermind optimized away variables can have 0 known locations...
                          //assert(locs.nonEmpty, s"FormalParameterInstance at 0x${parameterDie.getOffset.toHexString} should always have at least one known location.")
                          FormalParameterInstance(
                            getCachedOrMakeFormalParameterSignature(parameterDie
                              .getAbstractOrigin
                              .toScala
                              .getOrElse(
                                sys.error("Expected parameter child die of subprogram with abstract origin to also have an" +
                                  "abstract origin but abstract origin could not be found.")
                              ),
                            ),
                            parsedLocExprs
                          )
                        },
                      Seq() //TODO: getCachedOrMakeFunctionBodyPart will not work because variables etc have abstract origin instead of things like type..
                      /*
                    die
                      .children().asScala.toList
                      .filter(die => !die.hasTag(DwarfTag.formal_parameter))
                      .map(getCachedOrMakeFunctionBodyPart)

                       */
                    )
                  )
                case None => //assumes that function names are unique and if no abstract origin is involved (this case) the definition for the function only appears once
                  val funName = getSubprogramName(die)
                  val returnType = getSubprogramReturnType(die)
                  if (die.getDeclaration) {
                    SubprogramDeclaration(
                      funName,
                      returnType,
                      die
                        .children().asScala.toList
                        .filter(die => die.hasTag(DwarfTag.formal_parameter))
                        .map( parameterDie =>
                          FormalParameterDeclaration(makeTypeGraph(parameterDie.getTypeAttr.toScala.getOrElse(sys.error(s"parameter at 0x${parameterDie.getOffset.toHexString} has no type attribute present"))))
                        )
                    )
                  } else {
                    functions = functions.appended(
                      Subprogram(
                        funName,
                        die
                          .getFrameBase
                          .toScala
                          .map(DwarfOperationExprParser.parseLocationExpression(_, addressSize))
                          .getOrElse(sys.error(s"Subprogram at 0x${offset.toHexString} did not have DW_AT_frame_base present")),
                        getSubprogramReturnType(die),
                        die
                          .children().asScala.toList
                          .filter(die => die.hasTag(DwarfTag.formal_parameter)) //TODO: also consider DW_TAG_unspecified parameters for functions with variable number of parameters
                          .map { parameterDie =>
                            //if (parameterDie.getNameAttr.isEmpty) println("unknown ParameterName at offset: 0x" + parameterDie.getOffset.toHexString)
                            FormalParameter(
                              parameterDie.getNameAttr.orElseGet(() => s"<unknown parameter name at 0x${parameterDie.getOffset.toHexString}>"),
                              makeTypeGraph(parameterDie.getTypeAttr.get()),
                              parameterDie.getLocationAttr.asScala.toList.map(DwarfOperationExprParser.parseLocationExpression(_, addressSize))
                            )
                          },
                        die
                          .children().asScala.toList
                          .filter(die => !die.hasTag(DwarfTag.formal_parameter))
                          .map(getCachedOrMakeFunctionBodyPart)
                      )
                    )
                  }
              }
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
    assert(die.getTag.isTypeTag, s"die at 0x${die.getOffset.toHexString} is not a describing a type")

    val offset = die.getOffset
    //println("Die: " + die.getTag + " at: 0x" + offset.toHexString)
    dieCache.get(offset) match {
      case Some(cached) => cached match {
        case cType: CType => cType
        case _ => sys.error("expecting only DIEs containing type information in makeTypeGraph but got a die with" + die.getTag + "and offset: 0x" + offset.toHexString)
      }
      case None =>
        if (die.getDeclaration) { //check if type is a forward declaration.
          val typeDecl = typeDeclaration(die)
          dieCache = dieCache.updated(offset, typeDecl)

          return typeDecl
        }

        dieCache = dieCache.updated(offset, unknownType())
        val cType = die.getTag match {
          case DwarfTag.base_type =>
            baseType(
              die.getNameAttr.toScala.getOrElse(sys.error(s"base type at 0x${offset.toHexString} has no name")),
              die.getByteSizeAttr.toScala.getOrElse(sys.error(s"base type at 0x${offset.toHexString} has no byte size")).toInt,
              die.getEncodingAttr.toScala.getOrElse(sys.error(s"base type at 0x${offset.toHexString} has no encoding"))
            )
          case DwarfTag.typedef =>
            typeDef(
              die.getNameAttr.get(),
              makeTypeGraph(die.getTypeAttr.get())
            )
          case DwarfTag.array_type =>
            /*
            clang (version 19.1.7) creates dwarf information for arrays in 3 different ways:
            1: static size: the subrange(s) contain the DW_AT_count attribute. the Form of this attribute is a constant
                            and the value of the attribute is the static number of elements the array holds
            2: dynamic size: the subrange(s) contain the DW_AT_count attribute. the Form of this attribute is an address
                            and the value of the attribute points to a DW_TAG_variable DIE with the name "__vla_expr?".
                            the "?" is a placeholder for an index (in the case of multiple dynamically sized arrays
                            being present). This DIE describes the location of the size of the dynamic array
            3: unknown size: the subrange(s) contain no DW_AT_count attribute
             */
            die.children().asScala.toList match {
              case Nil => sys.error(s"array_type without subrange_type at 0x${offset.toHexString}")
              case subranges =>
                val dimensions = subranges.map { subrange =>
                  val subType = makeTypeGraph(subrange.getTypeAttr.toScala.getOrElse(sys.error(s"subrange without type attribute at 0x${subrange.getOffset.toHexString}")))
                  val count = subrange.getFormForAttr(DwarfAttr.count).toScala match {
                    case Some(value) if value.isConstantForm =>
                      StaticCount(subrange
                        .getCountAttrAsConstant
                        .toScala
                        .getOrElse(sys.error(s"subrange die at 0x${subrange.getOffset.toHexString} had DW_AT_count with formtype constant but did not return a constant when queried"))
                        .toInt
                      )
                    case Some(value) if value.isAddressForm =>
                      val vla_exprdie = subrange
                        .getCountAttrAsDie
                        .toScala
                        .getOrElse(sys.error(s"subrange die at 0x${subrange.getOffset.toHexString} had DW_AT_count with formtype address but did not return a dwarfdie when queried"))
                      val location = vla_exprdie.getLocationAttr.asScala.toList match {
                        case head :: Nil => Some(head)
                        case Nil => None
                        case list@_ => sys.error(s"found __vla_expr at 0x${vla_exprdie.getOffset.toHexString} has ${list.length} locations. this is unexpected")
                      }
                      DynamicCount(location.map(DwarfOperationExprParser.parseLocationExpression(_, vla_exprdie.getAddrSize)))
                    case None => //DW_AT_Count is missing
                      UnknownCount
                    case Some(value) =>
                      sys.error(s"got unexpected form value from subrange die at 0x${subrange.getOffset.toHexString}: $value")
                  }
                  //val count = subrange.getCountAttr.toScala.map(_.toInt)
                  (subType, count)
                }
                arrayType(
                  makeTypeGraph(die.getTypeAttr.get()),
                  dimensions)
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

  private def getSubprogramReturnType(die: DWARFDie): CType = {
    die.getTypeAttr.toScala match {
      case Some(typeDie) => makeTypeGraph(typeDie)
      //subprograms without a DW_AT_type field should always be treated as a void function ie no return value
      case None => voidType()
    }
  }

  private def getSubprogramName(die: DWARFDie): String = {
    assert(die.hasTag(DwarfTag.subprogram), s"expected die with subprogram tag but got ${die.getTag} instead.")
    die.getNameAttr.toScala.getOrElse(s"<unknown function name at 0x${die.getOffset.toHexString}>")
  }
  /**
   * Gets the name attribute of the parameter die or a readable unique name using the offset of the die as a guarantee
   * for its uniqueness
   * @param die with a [[DwarfTag.formal_parameter]] where the name needs to be extracted
   * @return throws an error if this is called on a die that is not a formal_parameter
   */
  private def getParameterName(die: DWARFDie): String = {
    assert(die.hasTag(DwarfTag.formal_parameter), s"expected die with formal_parameter tag but got ${die.getTag} instead.")
    die.getNameAttr.toScala.getOrElse(s"<unknown parameter name at 0x${die.getOffset.toHexString}>")
  }

  /**
   *
   * @param die with a [[DwarfTag.variable]] where the name needs to be extracted
   * @return throws an error
   */
  private def getVariableName(die: DWARFDie): String = {
    assert(die.hasTag(DwarfTag.variable), s"expected die with variable tag but got ${die.getTag} instead.")
    die.getNameAttr.toScala.getOrElse(s"unknown variable name at 0x${die.getOffset.toHexString}")
  }
  private def getCachedOrMakeFormalParameterSignature(parameterDie: DWARFDie): FormalParameterSignature = {
    dieCache.get(parameterDie.getOffset) match {
      case Some(cached) => cached match {
        case fps@FormalParameterSignature(_, _) => fps
        case _ => sys.error("")
      }
      case None =>
        val fps = FormalParameterSignature(
          getParameterName(parameterDie),
          makeTypeGraph(parameterDie
            .getTypeAttr
            .toScala
            .getOrElse(sys.error(s"FormalParameter at 0x${parameterDie.getOffset.toHexString} in SubprogramSignature did not have DW_AT_type available"))))
        dieCache = dieCache.updated(parameterDie.getOffset, fps)
        fps
    }
  }

  private def getCachedOrMakeSubprogramSignature(subprogramDie: DWARFDie): SubprogramSignature = {
    dieCache.get(subprogramDie.getOffset) match {
      case Some(cached) => cached match {
        case ss@SubprogramSignature(_, _, _) => ss
        case anything@_ => sys.error(s"expected to find a SubprogramSignature but got $anything instead.")
      }
      case None =>
        val ss = SubprogramSignature(
          getSubprogramName(subprogramDie),
          getSubprogramReturnType(subprogramDie),
          subprogramDie.children()
            .asScala
            .toList
            .filter(die => die.hasTag(DwarfTag.formal_parameter))
            .map(getCachedOrMakeFormalParameterSignature)
        )
        dieCache = dieCache.updated(subprogramDie.getOffset, ss)
        ss
    }
  }

  private def getCachedOrMakeFunctionBodyPart(subprogramBodyChild: DWARFDie): CConcept = {
    dieCache.get(subprogramBodyChild.getOffset) match {
      case Some(cached) => cached
      case None => subprogramBodyChild.getTag match {
        case DwarfTag.variable => Variable(
          getVariableName(subprogramBodyChild),
          makeTypeGraph(subprogramBodyChild.getTypeAttr.toScala.getOrElse(sys.error(s"variable die at 0x${subprogramBodyChild.getOffset.toHexString} without a type"))),
          subprogramBodyChild.getLocationAttr.asScala.toList.map(DwarfOperationExprParser.parseLocationExpression(_, subprogramBodyChild.getAddrSize))
        )
        case DwarfTag.lexical_block => 
          LexicalBlock(
            /*
            subprogramBodyChild
              .getLowHighPC.toScala.map(List(_))
              //.orElse(subprogramBodyChild.getRanges.toScala) //TODO: implement Ranges JNI wrapper to support lexical blocks that are split in different
              .getOrElse(sys.error(s"Lexical block at 0x${subprogramBodyChild.getOffset.toHexString} did not have lowhighPC attribute pair")),
             */
            subprogramBodyChild.children().asScala.toList.map(getCachedOrMakeFunctionBodyPart)
          )
        case tag@_ => UnsupportedCConcept(tag.name())
      }
    }
  }
}