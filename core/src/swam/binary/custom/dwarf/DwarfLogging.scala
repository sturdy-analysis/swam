package swam.binary.custom.dwarf

import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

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
  private def formatCConcept(concept: CConcept, indent: String = ""): String = concept match {
    case GlobalVariable(name, varType, location) =>
      s"${indent}GlobalVariable(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")}," +
        s"\n$indent  location=${LocationExpressionParser.parseLocationExpression(location, 4)})"

    case Variable(name, varType, location) =>
      s"${indent}Variable(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")}," +
        s"\n$indent  location=${formatLocation(location)})"

    case VariableOrigin(name, varType) =>
      s"${indent}VariableOrigin(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")})"

    case VariableInlined(origin, location) =>
      s"${indent}VariableInlined(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${formatLocation(location)})"

    case FormalParameter(name, paramType, location) =>
      s"${indent}FormalParameter(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paramType, indent + "    ")}," +
        s"\n$indent  location=${formatLocation(location)})"

    case FormalParameterSignature(name, paramType) =>
      s"${indent}FormalParameterOrigin(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paramType, indent + "    ")})"

    case InlinedFormalParameter(origin, location) =>
      s"${indent}FormalParameterInlined(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${formatLocation(location)})"

    case Subprogram(name, frameBase, returnType, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "    ")).mkString("\n")
      val bodyStr = if (body.isEmpty) {
        s"$indent    <no body entries found>"
      } else {
        body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      }
      s"${indent}Subprogram(" +
        s"\n$indent  name=$name," +
        s"\n$indent  frameBase=${formatLocation(List(frameBase))}" +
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

    case SubprogramInstance(origin, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "    ")).mkString("\n")
      val bodyStr = if (body.isEmpty) {
        s"<no body entries found>"
      } else {
        body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      }
      s"${indent}SubprogramInstance(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  parameters=\n$paramsStr," +
        s"\n$indent  body=\n$bodyStr)"

    case FormalParameterInstance(origin, location) =>
      s"${indent}FormalParameterInstance(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${formatLocation(location)})"

    case InlinedFormalParameter(origin, location) =>
      s"${indent}InlinedFormalParameter(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${formatLocation(location)})"

    case LexicalBlock(body) =>
      val bodyStr = body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      s"${indent}LexicalBlock(" +
        //s"\n$indent  range=${range.toString}" +
        s"\n$indent  body=\n$bodyStr)"


    case UnsupportedCConcept(msg) =>
      s"${indent}UnsupportedConcept($msg)"

    case missing@_ => sys.error(s"${missing.getClass} does not have a case in formatCConcept yet.")
  }

  /**
   * Nicely formats a CType for logging/inspection.
   */
  private def formatCType(ctype: CType, indent: String = ""): String = ctype match {
    case baseType(name, bytesize, encoding) =>
      s"${indent}baseType(name=$name, bytesize=$bytesize, encoding=$encoding)"

    case typeDef(aliasName, typ) =>
      s"${indent}typeDef(aliasName=$aliasName, type=\n${formatCType(typ, indent + "  ")})"

    case arrayType(elemType, dimensions) =>
      val dimStrings = dimensions.zipWithIndex.map { case ((subType, count), idx) =>
        s"""$indent  dimension $idx:
           |${formatCType(subType, indent + "    ")}
           |$indent    count=${count.getOrElse("unknown")}""".stripMargin
      }.mkString("\n")

      s"""${indent}arrayType(
         |$indent  elemType=\n${formatCType(elemType, indent + "    ")}
         |$dimStrings
         |$indent)""".stripMargin

    case structureType(name, byteSize, members) =>
      val membersStr = members.map { case (n, loc, t) =>
        s"$indent  $n @ $loc :\n${formatCType(t, indent + "    ")}"
      }.mkString("\n")
      s"${indent}structureType(name=$name, byteSize=$byteSize)\n$membersStr"

    case enumType(name, byteSize, elemType, elems) =>
      val elemsStr = elems.map { case (n, v) => s"$n -> $v" }.mkString(", ")
      s"${indent}enumType(name=$name, byteSize=$byteSize, elemType=\n${formatCType(elemType, indent + "  ")}, elems=[$elemsStr])"

    case pointerType(inner, addressSize) =>
      s"${indent}pointerType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case constType(inner) =>
      s"${indent}constType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case volatileType(inner) =>
      s"${indent}volatileType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case atomicType(inner) =>
      s"${indent}atomicType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case subroutineType(returnType, paramTypes) =>
      val paramsStr = paramTypes.map(formatCType(_, indent + "  ")).mkString(",\n")
      s"${indent}subroutineType(\n$indent  returnType=\n${formatCType(returnType, indent + "    ")},\n$indent  paramTypes=[\n$paramsStr\n$indent  ]\n$indent)"

    case voidType() =>
      s"${indent}voidType"

    case unknownType() =>
      s"${indent}unknownType"

    case td: typeDeclaration =>
      s"${indent}typeDeclaration(die at 0x${td.die.getOffset.toHexString})"

  }
  
  private def formatLocation(location: List[DWARFLocationExpression]): String = {
    //location.mkString("[", ", ", "]")
    location
      .map(locExpr => LocationExpressionParser.parseLocationExpression(locExpr, addressSize))
      .mkString("[", ", ", "]")
  }
}
