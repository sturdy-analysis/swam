package swam.binary.custom.dwarf.llvm;

import java.util.Optional;

public final class DWARFLocationExpression {
    private final byte[] expression;   // raw DWARF expression bytes
    private final DWARFAddressRange pcRange; // [lowPC, highPC], empty if no range

    public DWARFLocationExpression(byte[] expression, DWARFAddressRange pcRange) {
        this.expression = expression;
        this.pcRange = pcRange;
    }

    public byte[] getExpression() { return expression; }

    /** Returns Optional containing {lowPC, highPC} */
    public Optional<DWARFAddressRange> getPcRange() {
        return Optional.ofNullable(pcRange);
    }

    public boolean hasRange() { return pcRange != null; }
}
