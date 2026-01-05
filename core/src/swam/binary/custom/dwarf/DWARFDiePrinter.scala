package swam.binary.custom.dwarf

object DWARFDiePrinter {

  def printDWARFDie(die: DWARFDie, indent: String = ""): String = die match {
    case GlobalVariable(name, varType, location) =>
      s"${indent}GlobalVariable(name=$name, type=\n${CTypePrinter.printCType(varType, indent + "  ")}, location=$location)"

    case Variable(name, varType, location) =>
      s"${indent}Variable(name=$name, type=\n${CTypePrinter.printCType(varType, indent + "  ")}, location=$location)"

    case Parameter(name, paraType) =>
      s"${indent}Parameter(name=$name, type=\n${CTypePrinter.printCType(paraType, indent + "  ")})"

    case Subprogram(name, parameters, body) =>
      val paramsStr = parameters.map(p => printDWARFDie(p, indent + "  ")).mkString("\n")
      val bodyStr = body.map(b => printDWARFDie(b, indent + "  ")).mkString("\n")
      s"${indent}Subprogram(name=$name)\n${indent}  Parameters:\n$paramsStr\n${indent}  Body:\n$bodyStr"

    case InlinedVariable(origin, location) =>
      s"${indent}InlinedVariable(origin=\n${printDWARFDie(origin, indent + "  ")}, location=$location)"

    case InlinedSubroutine(subprogram, body) =>
      val bodyStr = body.map(b => printDWARFDie(b, indent + "  ")).mkString("\n")
      s"${indent}InlinedSubroutine(subprogram=\n${printDWARFDie(subprogram, indent + "  ")})\n$bodyStr"
  }

}
