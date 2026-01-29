package swam.binary.custom.dwarf.llvm;

public record DWARFAddressRange(long lowPC, long highPC) {
    public DWARFAddressRange {
        if (highPC < lowPC) {
            throw new IllegalArgumentException("highPC must be >= lowPC (low: 0x" + Long.toHexString(lowPC) + ", high: 0x" + Long.toHexString(highPC) + ")");
        }
    }

    /**
     * @return formatted string containing the range
     */
    @Override
    public String toString() {
        return String.format("[0x%x, 0x%x)", lowPC, highPC);
    }
}
