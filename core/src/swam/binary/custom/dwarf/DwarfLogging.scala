package swam.binary.custom.dwarf

object DwarfLogging {

  def formatAST(ast: DwarfSyntaxTree): String = {
    //TODO extra case to distinguish if there are not functions or globals to format
    val result = "Full Syntax Tree Output:\n" +
      "========================\n" +
      "========Globals=========\n" +
      "========================\n" +
      ast.globals.map(globalVariable => formatCConcept(globalVariable)).mkString("\n") + "\n" +
      "========================\n" +
      "========Functions=======\n" +
      "========================\n" +
      ast.functions.map(subprogram => formatCConcept(subprogram)).mkString("\n")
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
        s"\n$indent  location=${location.mkString("[", ", ", "]")})"

    case VariableOrigin(name, varType) =>
      s"${indent}VariableOrigin(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(varType, indent + "    ")})"

    case VariableInlined(origin, location) =>
      s"${indent}VariableInlined(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${location.mkString("[", ", ", "]")})"

    case FormalParameter(name, paramType, location) =>
      s"${indent}FormalParameter(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paramType, indent + "    ")}," +
        s"\n$indent  location=${location.mkString("[", ", ", "]")})"

    case FormalParameterSignature(name, paramType) =>
      s"${indent}FormalParameterOrigin(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paramType, indent + "    ")})"

    case InlinedFormalParameter(origin, location) =>
      s"${indent}FormalParameterInlined(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${location.mkString("[", ", ", "]")})"

    case Subprogram(name, returnType, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "    ")).mkString("\n")
      val bodyStr = if (body.isEmpty) {
        s"$indent    <no body entries found>"
      } else {
        body.map(b => formatCConcept(b, indent + "    ")).mkString("\n")
      }
      s"${indent}Subprogram(" +
        s"\n$indent  name=$name," +
        s"\n$indent  returnType=$returnType," +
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
        s"\n$indent  location=${location.mkString("[", ", ", "]")})"

    case InlinedFormalParameter(origin, location) =>
      s"${indent}InlinedFormalParameter(" +
        s"\n$indent  origin=\n${formatCConcept(origin, indent + "    ")}," +
        s"\n$indent  location=${location.mkString("[", ", ", "]")})"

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
  private def formatCType(ctype: CType, indent: String = ""): String = ctype match {
    case baseType(name, bytesize, encoding) =>
      s"${indent}baseType(name=$name, bytesize=$bytesize, encoding=$encoding)"

    case typeDef(aliasName, typ) =>
      s"${indent}typeDef(aliasName=$aliasName, type=\n${formatCType(typ, indent + "  ")})"

    case arrayType(elemType, subrangeTypeRef, subrangeVal) =>
      s"""${indent}arrayType(
         |$indent  elemType=\n${formatCType(elemType, indent + "    ")},
         |$indent  subrangeTypeRef=\n${formatCType(subrangeTypeRef, indent + "    ")},
         |$indent  subrangeVal=${subrangeVal.getOrElse("unknown")}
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
      s"${indent}subroutineType(\n$indent  returnType=\n${formatCType(returnType, indent + "    ")},\n${indent}  paramTypes=[\n$paramsStr\n$indent  ]\n$indent)"

    case voidType() =>
      s"${indent}voidType"

    case unknownType() =>
      s"${indent}unknownType"

    case td: typeDeclaration =>
      s"${indent}typeDeclaration(die at 0x${td.die.getOffset.toHexString})"

  }
}
