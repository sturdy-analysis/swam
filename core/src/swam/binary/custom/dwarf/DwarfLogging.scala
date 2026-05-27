package swam.binary.custom.dwarf

import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

import java.util
import java.util.Collections

object DwarfLogging {
  private var addressSize = 4
  def formatAST(ast: DwarfSyntaxTree): String = {
    addressSize = ast.addressSize
    //TODO extra case to distinguish if there are not functions or globals to format
    val result = "Full Syntax Tree Output:\n" + (if (ast.globals.isEmpty) {
      "========================\n" +
        "=======No Globals=======\n"
    } else {
      "========================\n" +
        "========Globals=========\n" +
        "========================\n" +
        ast.globals.map(globalVariable => formatCConcept(globalVariable)).mkString("\n") + "\n"
    }) + (if (ast.functions.isEmpty) {
      "========================\n" +
        "======No Functions======\n" +
        "========================\n"
    } else {
      "========================\n" +
        "========Functions=======\n" +
        "========================\n" +
        ast.functions.map(subprogram => formatCConcept(subprogram)).mkString("\n")
    })
    result
  }
  /**
   * Nicely formats a CConcept for logging/inspection.
   */
  def formatCConcept(concept: CConcept, indent: String = ""): String = concept match {
    case GlobalVariable(name, varType, location) =>
      s"${indent}GlobalVariable(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case Variable(name, varType, location) =>
      s"${indent}Variable(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case VariableOrigin(name, varType) =>
      s"${indent}VariableOrigin(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")})"

    case VariableInlined(origin, location) =>
      s"${indent}VariableInlined(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case FormalParameter(name, paramType, location) =>
      s"${indent}FormalParameter(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paramType, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case FormalParameterSignature(name, paramType) =>
      s"${indent}FormalParameterOrigin(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paramType, indent + "    ")})"

    case InlinedFormalParameter(origin, location) =>
      s"${indent}FormalParameterInlined(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case Subprogram(name, frameBase, returnType, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "    ")).mkString("\n")
      val bodyStr = if (body.isEmpty) {
        s"$indent    <no body entries found>"
      } else {
        body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      }
      s"${indent}Subprogram(" +
        s"\n$indent  name=$name," +
        s"\n$indent  frameBase=$frameBase" +
        s"\n$indent  returnType=${formatCType(returnType)}," +
        s"\n$indent  parameters=\n$paramsStr," +
        s"\n$indent  body=\n$bodyStr)"

    case InlinedSubroutine(name, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "  ")).mkString("\n")
      val bodyStr = if (body.isEmpty) {
        s"<no body entries found>"
      } else {
        body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      }
      s"${indent}InlinedSubroutine(" +
        s"\n$indent  name=$name," +
        s"\n$indent  parameters=\n$paramsStr," +
        s"\n$indent  body=\n$bodyStr)"

    case SubprogramSignature(name, returnType, parameters) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "    ")).mkString("\n")
      s"${indent}SubprogramSignature(" +
        s"\n$indent  name=$name," +
        s"\n$indent  returnType=\n${formatCType(returnType, indent + "    ")}," +
        s"\n$indent  parameters=\n$paramsStr)"

    case SubprogramInstance(origin, frame_base, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "    ")).mkString("\n")
      val bodyStr = if (body.isEmpty) {
        s"<no body entries found>"
      } else {
        body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      }
      s"${indent}SubprogramInstance(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  frame_base=$frame_base}" +
        s"\n$indent  parameters=\n$paramsStr," +
        s"\n$indent  body=\n$bodyStr)"

    case FormalParameterInstance(origin, location) =>
      s"${indent}FormalParameterInstance(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case InlinedFormalParameter(origin, location) =>
      s"${indent}InlinedFormalParameter(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=$location)"

    case LexicalBlock(range, body) =>
      val bodyStr = body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      s"${indent}LexicalBlock(" +
        s"\n$indent  range=${range.toString}" +
        s"\n$indent  body=\n$bodyStr)"


    case UnsupportedCConcept(msg) =>
      s"${indent}UnsupportedConcept($msg)"

    case missing@_ => sys.error(s"${missing.getClass} does not have a case in formatCConcept yet.")
  }

  /**
   * Nicely formats a CType for logging/inspection.
   */
  def formatCType(ctype: CType, indent: String = ""): String = {
    // Tracks specific object references currently active in this print traversal branch
    val visited = Collections.newSetFromMap(new util.IdentityHashMap[CType, java.lang.Boolean]())

    def loop(t: CType, currIndent: String): String = {
      if (visited.contains(t)) {
        t match {
          case structureType(name, _, _) => return s"${currIndent}structureType(name=$name) <cyclic loop backlink>"
          case _ => return s"${currIndent}<cyclic loop backlink>"
        }
      }

      visited.add(t)

      val out = t match {
        case baseType(name, bytesize, encoding) =>
          s"${currIndent}baseType(name=$name, bytesize=$bytesize, encoding=$encoding)"

        case typeDef(aliasName, typ) =>
          s"${currIndent}typeDef(aliasName=$aliasName, type=\n${loop(typ, currIndent + "  ")})"

        case arrayType(elemType, dimensions) =>
          val dimStrings = dimensions.zipWithIndex.map { case ((subType, count), idx) =>
            s"""$currIndent  dimension $idx:
               |${loop(subType, currIndent + "    ")}
               |$currIndent    count=${count}""".stripMargin
          }.mkString("\n")

          s"""${currIndent}arrayType(
             |$currIndent  elemType=\n${loop(elemType, currIndent + "    ")}
             |$dimStrings
             |$currIndent)""".stripMargin

        case structureType(name, byteSize, members) =>
          val membersStr = members.map { case (n, loc, memberType) =>
            s"$currIndent  $n @ $loc :\n${loop(memberType, currIndent + "    ")}"
          }.mkString("\n")
          s"${currIndent}structureType(name=$name, byteSize=$byteSize)\n$membersStr"

        case enumType(name, byteSize, elemType, elems) =>
          val elemsStr = elems.map { case (n, v) => s"$n -> $v" }.mkString(", ")
          s"${currIndent}enumType(name=$name, byteSize=$byteSize, elemType=\n${loop(elemType, currIndent + "  ")}, elems=[$elemsStr])"

        case pointerType(inner, addressSize) =>
          s"${currIndent}pointerType(\n${loop(inner, currIndent + "  ")}\n$currIndent)"

        case constType(inner) =>
          s"${currIndent}constType(\n${loop(inner, currIndent + "  ")}\n$currIndent)"

        case volatileType(inner) =>
          s"${currIndent}volatileType(\n${loop(inner, currIndent + "  ")}\n$currIndent)"

        case atomicType(inner) =>
          s"${currIndent}atomicType(\n${loop(inner, currIndent + "  ")}\n$currIndent)"

        case subroutineType(returnType, paramTypes) =>
          val paramsStr = paramTypes.map(loop(_, currIndent + "  ")).mkString(",\n")
          s"${currIndent}subroutineType(\n$currIndent  returnType=\n${loop(returnType, currIndent + "    ")},\n$currIndent  paramTypes=[\n$paramsStr\n$currIndent  ]\n$currIndent)"

        case VoidType =>
          s"${currIndent}voidType"

        case UnknownType =>
          s"${currIndent}UnknownType"

        case td: typeDeclaration =>
          s"${currIndent}typeDeclaration(die at 0x${td.die.getOffset.toHexString})"
      }

      visited.remove(t)
      out
    }

    loop(ctype, indent)
  }
  
  private def formatLocation(location: List[DWARFLocationExpression]): String = {
    //location.mkString("[", ", ", "]")
    location
      .map(locExpr => DwarfOperationExprParser.parseLocationExpression(locExpr, addressSize))
      .mkString("[", ", ", "]")
  }
}
