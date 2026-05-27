package swam.binary.custom.dwarf

import swam.binary.custom.dwarf.CType
import swam.binary.custom.dwarf.llvm.{DWARFAddressRange, DWARFLocationExpression}

abstract class CConcept

sealed trait VariableConcept extends CConcept
case class GlobalVariable(name: String, varType: CType, location: DwarfOperationSequence) extends VariableConcept
case class Variable(name: String, varType: CType, location: List[DwarfOperationSequence]) extends VariableConcept
case class VariableOrigin(name: String, varType: CType) extends VariableConcept
case class VariableInlined(origin: VariableOrigin, location: List[DwarfOperationSequence]) extends VariableConcept

/** captures the concept of things that resemble a parameter (usually of a function) */
sealed trait ParameterConcept extends CConcept

case class FormalParameterDeclaration(paramType: CType) extends ParameterConcept

/** normal parameter for normal subprograms */
case class FormalParameter(name: String, paramType: CType, location: List[DwarfOperationSequence]) extends ParameterConcept

/** parameter for when only the signature of the function is described */
case class FormalParameterSignature(name: String, paramType: CType) extends ParameterConcept
case class FormalParameterInstance(origin: FormalParameterSignature, location: List[DwarfOperationSequence]) extends ParameterConcept

case class InlinedFormalParameter(origin: FormalParameterSignature, location: List[DwarfOperationSequence]) extends ParameterConcept


/** captures the concept of things that resemble a function */
sealed trait FunctionConcept extends CConcept

/** forward declaration of a function */
case class SubprogramDeclaration(name: String, returnType: CType, parameters: Seq[FormalParameterDeclaration]) extends FunctionConcept

/** normal (non-inlined) Subprograms */
case class Subprogram(name: String, frameBase: DwarfOperationSequence, returnType: CType, parameters: Seq[FormalParameter], body: Seq[CConcept]) extends FunctionConcept

/** SubprogramSignature only represents the signature usually for inlined functions */
case class SubprogramSignature(name: String, returnType: CType, parameters: Seq[FormalParameterSignature]) extends FunctionConcept

/** Inlined Subprograms that are exported from the wasm module also get put in the binary once as a normal callable function
 * this is the non-inlined version of functions that are normally inlined but due to being exported from the module need an
 * additional representation in the binary */
case class SubprogramInstance(origin: SubprogramSignature, frame_base: DwarfOperationSequence, parameters: Seq[FormalParameterInstance], body: Seq[CConcept]) extends FunctionConcept

/** This describes an actual inlined function that is inlined in some other function */
case class InlinedSubroutine(name: String, parameters: Seq[InlinedFormalParameter], body: Seq[CConcept]) extends FunctionConcept


case class GNU_call_site(callTo: FunctionConcept, location: DwarfOperationSequence) extends CConcept
case class LexicalBlock(range: List[DWARFAddressRange], body: Seq[CConcept]) extends CConcept


case class UnsupportedCConcept(msg: String) extends CConcept
//.. add more die types as needed