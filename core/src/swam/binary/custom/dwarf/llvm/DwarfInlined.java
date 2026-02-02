package swam.binary.custom.dwarf.llvm;

public enum DwarfInlined {
    DW_INL_not_inlined(0x0),
    DW_INL_inlined(0x1),
    DW_INL_declared_not_inlined(0x2),
    DW_INL_declared_inlined(0x3);

    private final int value;

    // Private constructor
    DwarfInlined(int value) {
        this.value = value;
    }

    public static DwarfInlined fromValue(int v) {
        for (DwarfInlined enc : values()) {
            if (enc.value == v) return enc;
        }
        //I know this a weird approach code but llvm does not list the enum, but I don't want to deal with just using
        // integers instead of more readable enum names.
        throw new RuntimeException("Encountered an unknown DwarfForm. Perhaps update 'DwarfForm.java' to" +
                "contain all tag values, that dwarf can produce. llvm_DWARFContext.cpp contains the printAllTags" +
                "function which can be used to output a copy-pastable list into the DwarfTag.java enum.");
    }
}
