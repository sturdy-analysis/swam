package swam.binary.custom.dwarf

object DwarfLogging {
  /**
   * @param concept to be formated
   * @param indent indentation for easier readability
   * @return 'nicely' formated String of a textual representation of the concept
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

    case Parameter(name, paraType) =>
      s"${indent}Parameter(" +
        s"\n$indent  name=$name," +
        s"\n$indent  type=\n${formatCType(paraType, indent + "    ")})"

    case Subprogram(name, parameters, body) =>
      val paramsStr = parameters.map(p => formatCConcept(p, indent + "  ")).mkString("\n")
      val bodyStr = body.map(b => formatCConcept(b, indent + "  ")).mkString("\n")
      s"${indent}Subprogram(" +
        s"\n$indent  name=$name," +
        s"\n$indent  parameters=$paramsStr," +
        s"\n$indent  body=\n$bodyStr)"

    case InlinedVariable(origin, location) =>
      s"${indent}InlinedVariable(origin=\n${formatCConcept(origin, indent + "  ")}, location=$location)"

    case InlinedSubroutine(subprogram, body) =>
      val bodyStr = body.map(b => formatCConcept(b, indent + "  ")).mkString("\n")
      s"${indent}InlinedSubroutine(subprogram=\n${formatCConcept(subprogram, indent + "  ")})\n$bodyStr"
  }

  /**
   * @param ctype type to be printed
   * @param indent indentation used to indent nested types for easier reading
   * @return 'nicely' formatted String containing a textual representation of the ctype passed
   */
  def formatCType(ctype: CType, indent: String = ""): String = ctype match {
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

    case pointerType(inner) =>
      s"${indent}pointerType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case constType(inner) =>
      s"${indent}constType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case volatileType(inner) =>
      s"${indent}volatileType(\n${formatCType(inner, indent + "  ")}\n$indent)"

    case atomicType(inner) =>
      s"${indent}atomicType(\n${formatCType(inner, indent + "  ")}\n$indent)"
  }

}
