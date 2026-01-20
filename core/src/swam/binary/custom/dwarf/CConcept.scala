package swam.binary.custom.dwarf

//import swam.binary.custom.dwarf.CType
import swam.binary.custom.dwarf.llvm.DWARFLocationExpression

//TODO: support inlined functions properly
abstract class CConcept

abstract class VariableConcept extends CConcept
case class GlobalVariable(name: String, varType: CType, location: DWARFLocationExpression) extends VariableConcept
case class Variable(name: String, varType: CType, location: List[DWARFLocationExpression]) extends VariableConcept
case class VariableOrigin(name: String, varType: CType) extends VariableConcept
case class VariableInlined(origin: VariableOrigin, location: List[DWARFLocationExpression]) extends VariableConcept

abstract class ParameterConcept extends CConcept
case class FormalParameter(name: String, paramType: CType, location: List[DWARFLocationExpression]) extends ParameterConcept
case class FormalParameterOrigin(name: String, paramType: CType) extends ParameterConcept
case class FormalParameterInlined(origin: FormalParameterOrigin, location: List[DWARFLocationExpression]) extends ParameterConcept


abstract class FunctionConcept extends CConcept
case class Subprogram(name: String, returnType: CType, parameters: Seq[FormalParameter], body: Seq[CConcept]) extends FunctionConcept
//SubprogramSignature only represents the signature
case class SubprogramSignature() extends FunctionConcept

case class AbstractSubprogram(origin: Subprogram) extends FunctionConcept
case class InlinedSubroutine(name: String, parameters: Seq[FormalParameterInlined], body: Seq[CConcept]) extends FunctionConcept