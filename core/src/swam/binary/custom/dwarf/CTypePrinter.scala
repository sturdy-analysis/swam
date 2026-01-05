package swam.binary.custom.dwarf

object CTypePrinter {

  def printCType(t: CType, indent: String = ""): String = t match {
    case baseType(name, bytesize, encoding) =>
      s"${indent}baseType(name=$name, bytesize=$bytesize, encoding=$encoding)"

    case typeDef(aliasName, typ) =>
      s"${indent}typeDef(aliasName=$aliasName, type=\n${printCType(typ, indent + "  ")})"

    case arrayType(elemType, subrangeTypeRef, subrangeVal) =>
      s"""${indent}arrayType(
         |${indent}  elemType=\n${printCType(elemType, indent + "    ")},
         |${indent}  subrangeTypeRef=\n${printCType(subrangeTypeRef, indent + "    ")},
         |${indent}  subrangeVal=${subrangeVal.getOrElse("unknown")}
         |${indent})""".stripMargin

    case structureType(name, byteSize, members) =>
      val membersStr = members.map { case (n, loc, t) =>
        s"${indent}  $n @ $loc :\n${printCType(t, indent + "    ")}"
      }.mkString("\n")
      s"${indent}structureType(name=$name, byteSize=$byteSize)\n$membersStr"

    case enumType(name, byteSize, elemType, elems) =>
      val elemsStr = elems.map { case (n, v) => s"$n -> $v" }.mkString(", ")
      s"${indent}enumType(name=$name, byteSize=$byteSize, elemType=\n${printCType(elemType, indent + "  ")}, elems=[$elemsStr])"

    case pointerType(inner) =>
      s"${indent}pointerType(\n${printCType(inner, indent + "  ")}\n$indent)"

    case constType(inner) =>
      s"${indent}constType(\n${printCType(inner, indent + "  ")}\n$indent)"

    case volatileType(inner) =>
      s"${indent}volatileType(\n${printCType(inner, indent + "  ")}\n$indent)"

    case atomicType(inner) =>
      s"${indent}atomicType(\n${printCType(inner, indent + "  ")}\n$indent)"
  }

}
