package swam.binary.custom.dwarf.llvm;

import java.util.Optional;

public final class DWARFLocationExpression {
    private final byte[] expression;   // raw DWARF expression bytes
    private final DWARFAddressRange pcRange;

    public DWARFLocationExpression(byte[] expression, DWARFAddressRange pcRange) {
        this.expression = expression;
        this.pcRange = pcRange;
        //System.out.println(this);
    }

    public byte[] getExpression() { return expression; }

    public Optional<DWARFAddressRange> getPcRange() {
        return Optional.ofNullable(pcRange);
    }

    public boolean hasRange() { return pcRange != null; }

    @Override
    public String toString() {
        StringBuilder exprStr = new StringBuilder();
        for (byte b : expression) {
            exprStr.append(String.format("%02x ", b));
        }
        String pcStr = pcRange != null
                ? String.format("[0x%x, 0x%x)", pcRange.lowPC(), pcRange.highPC())
                : "unknown";
        return String.format("(expression=%s, pcRange=%s)",
                exprStr.toString().trim(), pcStr);
    }
}
