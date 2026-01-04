package swam.binary.custom.dwarf.llvm;

public enum DwarfEncoding {
    address(0x1),
    boolean_(0x2),
    complex_float(0x3),
    float_(0x4),
    signed(0x5),
    signed_char(0x6),
    unsigned(0x7),
    unsigned_char(0x8),
    imaginary_float(0x9),
    packed_decimal(0xa),
    numeric_string(0xb),
    edited(0xc),
    signed_fixed(0xd),
    unsigned_fixed(0xe),
    decimal_float(0xf),
    UTF(0x10),
    UCS(0x11),
    ASCII(0x12),
    HP_complex_float(0x81),
    HP_float128(0x82),
    HP_complex_float128(0x83),
    HP_floathpintel(0x84),
    HP_imaginary_float90(0x85),
    HP_imaginary_float128(0x86),
    lo_user(0x80),
    hi_user(0xff);
    // The field that holds the assigned value
    private final int value;
    // Private constructor
    DwarfEncoding(int value) {
        this.value = value;
    }
    // Optional: lookup by value
    public static DwarfEncoding fromValue(int v) {
        for (DwarfEncoding enc : values()) {
            if (enc.value == v) return enc;
        }
        //I know this a weird approach code but llvm does not list the enum, but I don't want to deal with just using
        // integers instead of more readable enum names.
        throw new RuntimeException("Encountered an unknown DwarfTag. Perhaps update '/src/main/java/DwarfTag.java' to" +
                "contain all tag values, that dwarf can produce. llvm_DWARFContext.cpp contains the printAllTags" +
                "function which can be used to output a copy-pastable list into the DwarfTag.java enum.");
    }
}
