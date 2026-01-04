package swam.binary.custom.dwarf

//import swam.binary.custom.dwarf.CType
import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

//TODO: support inlined functions
abstract class DWARFDie
case class GlobalVariable(name: String, varType: CType, location: DWARFLocationExpression) extends DWARFDie
case class Variable(name: String, varType: CType, location: DWARFLocationExpression) extends DWARFDie
case class Parameter(name: String, paraType: CType) extends DWARFDie
case class Subprogram(name: String, parameters: Seq[Parameter], body: Seq[DWARFDie]) extends DWARFDie

case class InlinedVariable(origin: Variable, location: DWARFLocationExpression) extends DWARFDie
case class InlinedSubroutine(subprogram: Subprogram, body: Seq[DWARFDie]) extends DWARFDie

