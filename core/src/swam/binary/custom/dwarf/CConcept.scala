package swam.binary.custom.dwarf

//import swam.binary.custom.dwarf.CType
import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

//TODO: support inlined functions properly
abstract class CConcept
case class GlobalVariable(name: String, varType: CType, location: DWARFLocationExpression) extends CConcept
case class Variable(name: String, varType: CType, location: DWARFLocationExpression) extends CConcept
case class Parameter(name: String, paramType: CType) extends CConcept
case class Subprogram(name: String, parameters: Seq[Parameter], body: Seq[CConcept]) extends CConcept

case class InlinedVariable(origin: Variable, location: DWARFLocationExpression) extends CConcept
case class InlinedSubroutine(subprogram: Subprogram, body: Seq[CConcept]) extends CConcept

