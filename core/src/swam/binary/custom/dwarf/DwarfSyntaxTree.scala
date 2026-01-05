package swam.binary.custom.dwarf

case class DwarfSyntaxTree(globals: Seq[GlobalVariable], functions: Seq[Subprogram])
