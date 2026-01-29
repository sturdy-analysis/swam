package swam.binary.custom.dwarf.llvm;

public enum DwarfForm {
    addr (0x1),
    block2 (0x3),
    block4 (0x4),
    data2 (0x5),
    data4 (0x6),
    data8 (0x7),
    string (0x8),
    block (0x9),
    block1 (0xa),
    data1 (0xb),
    flag (0xc),
    sdata (0xd),
    strp (0xe),
    udata (0xf),
    ref_addr (0x10),
    ref1 (0x11),
    ref2 (0x12),
    ref4 (0x13),
    ref8 (0x14),
    ref_udata (0x15),
    indirect (0x16),
    sec_offset (0x17),
    exprloc (0x18),
    flag_present (0x19),
    ref_sig8 (0x20),
    strx (0x1a),
    addrx (0x1b),
    ref_sup4 (0x1c),
    strp_sup (0x1d),
    data16 (0x1e),
    line_strp (0x1f),
    implicit_const (0x21),
    loclistx (0x22),
    rnglistx (0x23),
    ref_sup8 (0x24),
    strx1 (0x25),
    strx2 (0x26),
    strx3 (0x27),
    strx4 (0x28),
    addrx1 (0x29),
    addrx2 (0x2a),
    addrx3 (0x2b),
    addrx4 (0x2c),
    GNU_addr_index (0x1f01),
    GNU_str_index (0x1f02),
    GNU_ref_alt (0x1f20),
    GNU_strp_alt (0x1f21),
    LLVM_addrx_offset (0x2001),
    DW_FORM_lo_user (0x1f00),
    DW_FORM_hi_user (0xffff);

    private final int value;

    // Private constructor
    DwarfForm(int value) {
        this.value = value;
    }

    public static DwarfForm fromValue(int v) {
        for (DwarfForm enc : values()) {
            if (enc.value == v) return enc;
        }
        //I know this a weird approach code but llvm does not list the enum, but I don't want to deal with just using
        // integers instead of more readable enum names.
        throw new RuntimeException("Encountered an unknown DwarfForm. Perhaps update 'DwarfForm.java' to" +
                "contain all tag values, that dwarf can produce. llvm_DWARFContext.cpp contains the printAllTags" +
                "function which can be used to output a copy-pastable list into the DwarfTag.java enum.");
    }

    public boolean isAddressForm() {
        return switch (this) {
            case addr, addrx, addrx1, addrx2, addrx3, addrx4, ref_addr, ref1, ref2, ref4, ref8, ref_udata, ref_sig8 ->
                    true;
            default -> false;
        };
    }

    public boolean isConstantForm() {
        return switch (this) {
            case data1, data2, data4, data8, udata, sdata, implicit_const -> true;
            default -> false;
        };
    }
}
