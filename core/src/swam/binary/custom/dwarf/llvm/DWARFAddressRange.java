package swam.binary.custom.dwarf.llvm;

public class DWARFAddressRange {
    private final long lowPC;
    private final long highPC;

    public DWARFAddressRange(long lowPC, long highPC) {
        if (highPC < lowPC) {
            throw new IllegalArgumentException("highPC must be >= lowPC");
        }
        this.lowPC = lowPC;
        this.highPC = highPC;
    }

    public long getLowPC() { return lowPC; }
    public long getHighPC() { return highPC; }

    /**
     * @return formatted string containg the range
     */
    @Override
    public String toString() {
        return String.format("[0x%x, 0x%x)", lowPC, highPC);
    }
}
