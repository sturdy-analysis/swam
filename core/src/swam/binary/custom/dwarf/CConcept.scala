package swam.binary.custom.dwarf

//import swam.binary.custom.dwarf.CType
import swam.binary.custom.dwarf.llvm.{DWARFAddressRange, DWARFLocationExpression}

//TODO: support inlined functions properly
abstract class CConcept

abstract class VariableConcept extends CConcept
case class GlobalVariable(name: String, varType: CType, location: DWARFLocationExpression) extends VariableConcept
case class Variable(name: String, varType: CType, location: List[DWARFLocationExpression]) extends VariableConcept
case class VariableOrigin(name: String, varType: CType) extends VariableConcept
case class VariableInlined(origin: VariableOrigin, location: List[DWARFLocationExpression]) extends VariableConcept

/** captures the concept of things that resemble a parameter (usually of a function) */
abstract class ParameterConcept extends CConcept

case class FormalParameterDeclaration(paramType: CType) extends ParameterConcept

/** normal parameter for normal subprograms */
case class FormalParameter(name: String, paramType: CType, location: List[DWARFLocationExpression]) extends ParameterConcept

/** parameter for when only the signature of the function is described */
case class FormalParameterSignature(name: String, paramType: CType) extends ParameterConcept
case class FormalParameterInstance(origin: FormalParameterSignature, location: List[DWARFLocationExpression]) extends ParameterConcept

case class InlinedFormalParameter(origin: FormalParameterSignature, location: List[DWARFLocationExpression]) extends ParameterConcept


/** captures the concept of things that resembler a function */
abstract class FunctionConcept extends CConcept

/** forward declaration of a function */
case class SubprogramDeclaration(name: String, returnType: CType, parameters: Seq[FormalParameterDeclaration]) extends FunctionConcept

/** normal (non-inlined) Subprograms */
case class Subprogram(name: String, frameBase: DWARFLocationExpression, returnType: CType, parameters: Seq[FormalParameter], body: Seq[CConcept]) extends FunctionConcept

/** SubprogramSignature only represents the signature usually for inlined functions */
case class SubprogramSignature(name: String, returnType: CType, parameters: Seq[FormalParameterSignature]) extends FunctionConcept

/** Inlined Subprograms that are exported from the wasm module also get put in the binary once as a normal callable function */
case class SubprogramInstance(origin: SubprogramSignature, /*range: DWARFAddressRange, frame_base: DwarfOperationExpr,*/ parameters: Seq[FormalParameterInstance], body: Seq[CConcept]) extends FunctionConcept

/** This describes an actual inlined function that is inlined in some other function */
case class InlinedSubroutine(name: String, parameters: Seq[InlinedFormalParameter], body: Seq[CConcept]) extends FunctionConcept


case class GNU_call_site(callTo: FunctionConcept, location: DWARFLocationExpression) extends CConcept
case class LexicalBlock(/*range: List[DWARFAddressRange], */body: Seq[CConcept]) extends CConcept


case class UnsupportedCConcept(msg: String) extends CConcept
//.. add more die types as needed