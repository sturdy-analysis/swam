package swam.binary.custom.dwarf.llvm;

import java.lang.ref.Cleaner;
import java.util.Arrays;
import java.util.List;
import java.util.Optional;

/**
 * This class allows access to the llvm::DWARFDie class.
 * currently supports:
 *      hasChildren()
 *      children() (returns an array instead of an iterator_range)
 *      getTag()
 *      getNameAttr() (DW_AT_name)
 *      getType
 */
public class DWARFDie implements AutoCloseable {
    private static final Cleaner CLEANER = Cleaner.create();
    private final Cleaner.Cleanable cleanable;
    private final DWARFContext owner;
    private final long handle;          // DWARFDieHandle*
    DWARFDie(long handle, DWARFContext owner) {
        this.handle = handle;
        this.owner = owner;
        cleanable = CLEANER.register(this, new NativeCleaner(handle, DWARFDie::destroy));
    }
    //native functions:
    static native void destroy(long handle);
    /**
     * @return true if this DWARFDie has child-Dies or false if it does not
     */
    public native boolean hasChildren();
    /**
     * Function to collect all child DWARFDies
     * @return array of handles pointing to native DWARFDie Wrapper Objects
     */
    private native long[] getChildHandles();
    private native int getAddrSizeFromUnit();
    /**
     * @return returns an int representing a Dwarf Tag
     */
    private native int getTagAsInteger();
    /**
     * @param dwarfAttr attribute to be extracted
     * @return a string containing the value of the targeted attribute
     */
    private native String getAttrAsString(int dwarfAttr); /*DwarfAttr.value*/

    /**
     * @param dwarfAttr attribute to be extracted
     * @return a pointer to a DWARFDieHandle Object containing the DWARFDie at the targeted attribute (if the attribute
     * does not contain a DWARFDie a nullpointer is returned
     */
    private native long getAttrAsDWARFDieHandle(int dwarfAttr); /*DwarfAttr.value*/

    /**
     * @param dwarfAttr attribute to be extracted
     * @return a 64-bit integer since java has no unsigned types the signed Long is used. Usually anything returned
     * should be treated as if it were an unsigned integer.
     */
    private native Long getAttrAsLong(int dwarfAttr); /*DwarfAttr.value*/

    /**
     * wraps the getLocations function of the DWARFDie C++ class 
     * @param dwarfAttr attribute expected to contain a DWARFLocationExpression value or a Location list
     * @return a list containing the possible locations of the variable
     */
    private native List<DWARFLocationExpression> getLocations(int dwarfAttr);

    /**
     * returns a boolean representing the value found at the passed dwarfAttr
     * @param dwarfFlagAttr to be extracted
     * @return true if flag is set; false if flag is not set
     */
    private native boolean getAttrAsBoolean(int dwarfFlagAttr);

    /**
     * @param dwarfAttr to be extracted
     * @return null if attribute does not exist, or a long representing an entry of the DwarfForm enum
     */
    private native Long getAttrForm(int dwarfAttr);


    /**
     * returns a list of all address ranges (this function wraps the identically named llvm function)
     * if both lowPC and highPC are present: both are extracted into a list containing one element:
     * the range between lowPC and highPC
     * @return List containing the AddressRanges of this dwarfDie (empty list if DwarfDie contains no address range information)
     */
    public native List<DWARFAddressRange> getAddressRanges();

    /**
     * @return the offset of this DWARFDie with respect to the DWARFUnit it is contained in
     */
    public native long getOffset();
    /**
     * just a function to have to be able to quickly test stuff without having to regenerate the JNI headers
     */
    public native void devTest();
    //JVM functions:
    /**
     * frees the native memory of the DWARFDieHandle
     */
    @Override
    public void close() { cleanable.clean(); }
    /**
     * Wrapper of the native function returning the offsets to create Java Objects
     * @return Java List containing all child DWARFDies of this DWARFDie
     */
    public List<DWARFDie> children() {
        return Arrays.stream(getChildHandles())
                .mapToObj(h -> new DWARFDie(h, this.owner))
                .toList();
    }
    /**
     * returns the tag of the DWARFDie
     */
    public DwarfTag getTag() { return DwarfTag.fromValue(getTagAsInteger()); }

    /**
     * @param cmp DWARFTag to be compared to
     * @return true if the Die.getTag and cmp are the same DWARFTag, false if they are not the same tag
     */
    public boolean hasTag(DwarfTag cmp) { return getTag().equals(cmp); }
    /**
     * tries to get the DW_AT_name attribute.
     */
    public Optional<String> getNameAttr() {
        String attrVal = getAttrAsString(DwarfAttr.name.getValue());
        if (attrVal == null) return Optional.empty();
        return Optional.of(attrVal);
    }

    /**
     * tries to get the DW_AT_type attribute.
     */
    public Optional<DWARFDie> getTypeAttr() {
        long handle = getAttrAsDWARFDieHandle(DwarfAttr.type.getValue());
        //System.out.println("trying to read DW_AT_type for die at: 0x" + Long.toHexString(this.getOffset()) + " with result " + handle);
        if (handle == 0) return Optional.empty();
        return Optional.of(new DWARFDie(handle, this.owner));
    }
    public Optional<DwarfEncoding> getEncodingAttr() {
        Long attrVal = getAttrAsLong(DwarfAttr.encoding.getValue());
        if (attrVal == null) return Optional.empty();
        return Optional.of(DwarfEncoding.fromValue(Math.toIntExact(attrVal)));
    }
    /**
     * tries to get the DW_AT_byte_size attribute.
     */
    public Optional<Long> getByteSizeAttr() {
        Long attrVal = getAttrAsLong(DwarfAttr.byte_size.getValue());
        return Optional.ofNullable(attrVal);
    }
    /**
     * tries to get the DW_AT_count attribute.
     */
    public Optional<Long> getCountAttrAsConstant() {
        Long attrVal = getAttrAsLong(DwarfAttr.count.getValue());
        return Optional.ofNullable(attrVal);
    }

    /**
     * tries to get the DW_AT_count attribute as a dwarfdie (for variable length arrays)
     */
    public Optional<DWARFDie> getCountAttrAsDie() {
        long handle = getAttrAsDWARFDieHandle(DwarfAttr.count.getValue());
        if (handle == 0) return Optional.empty();
        return Optional.of(new DWARFDie(handle, this.owner));
    }

    /**
     * gets the AddressByteSize of the owning unit in Bytes. This is important for the size of pointer types.
     * (usually a pointer should always have 8 bytes)
     */
    public int getAddrSize() {
        return getAddrSizeFromUnit();
    }

    /**
     * returns the value of the DW_AT_location attribute if it exists for this DWARFDie.
     * @return list containing the possible location descriptions of this DWARFDie. If the DW_AT_location attribute is
     * missing the list will be empty.
     */
    public List<DWARFLocationExpression> getLocationAttr() {
        return getLocations(DwarfAttr.location.getValue()); /* can return an empty list. this usually indicates a variable that has been optimized away */
    }

    /**
     * returns the DW_AT_data_member_location attribute if it exists for this DWARFDie.
     * @return optional containing the value or an empty optional if attribute is not present
     */
    public Optional<Long> getDataMemberLocation() {
        Long attrVal = getAttrAsLong(DwarfAttr.data_member_location.getValue());
        return Optional.ofNullable(attrVal);
    }
    /**
     * returns the DW_AT_const_value attribute if it exists for this DWARFDie.
     * @return optional containing the value or an empty optional if attribute is not present
     */
    public Optional<Long> getConstValue() {
        Long attrVal = getAttrAsLong(DwarfAttr.const_value.getValue());
        return Optional.ofNullable(attrVal);
    }

    /**
     * returns the Die pointed at by DW_AT_abstract_origin if the attribute is present
     * @return DWARFDie of the abstract origin of this
     */
    public Optional<DWARFDie> getAbstractOrigin() {
        long handle = getAttrAsDWARFDieHandle(DwarfAttr.abstract_origin.getValue());
        //System.out.println("trying to read DW_AT_abstract_origin for die at: 0x" + Long.toHexString(this.getOffset()) + " with result " + handle);
        if (handle == 0) return Optional.empty();
        return Optional.of(new DWARFDie(handle, this.owner));
    }

    /**
     * check whether a die is only a declaration or a full representation of the die
     * @return true if die is only a declaration (e.g. of a function or type), false if it is the full die
     */
    public boolean getDeclaration() {
        return getAttrAsBoolean(DwarfAttr.declaration.getValue());
    }

    public Optional<DWARFAddressRange> getLowHighPC() {
        Long lowPC = getAttrAsLong(DwarfAttr.low_pc.getValue());
        Long highRaw = getAttrAsLong(DwarfAttr.high_pc.getValue());

        if (lowPC == null || highRaw == null) {
            if (lowPC != null || highRaw != null) {
                System.out.println("lowPC=" + lowPC);
                System.out.println("highPC (relative to lowPC OR absolute)=" + highRaw);
                throw new RuntimeException(
                        "getLowHighPC: only one of low_pc or high_pc present. DIE offset: 0x"
                                + Long.toHexString(this.getOffset()));
            }
            return Optional.empty();
        }
        Optional<DwarfForm> highFormOpt = getFormForAttr(DwarfAttr.high_pc);
        if (highFormOpt.isEmpty()) {
            throw new RuntimeException(
                    "getLowHighPC: high_pc form is missing. DIE offset: 0x"
                            + Long.toHexString(this.getOffset()));
        }
        long highPC;
        DwarfForm highForm = highFormOpt.get();
        if (highForm.isAddressForm()) {
            highPC = highRaw;
        } else if (highForm.isConstantForm()) {
            highPC = lowPC + highRaw;
        } else {
            throw new IllegalStateException(
                    "Unsupported DW_AT_high_pc form: " + highForm + " (DIE offset 0x"
                            + Long.toHexString(this.getOffset()) + ")");
        }


        return Optional.of(new DWARFAddressRange(lowPC, highPC));
    }

    public Optional<DWARFLocationExpression> getFrameBase() {
        List<DWARFLocationExpression> fbLocation = getLocations(DwarfAttr.frame_base.getValue());
        //System.out.println("FrameBase for function: " + this.getNameAttr().orElse("<unknown function at 0x" + Long.toHexString(getOffset()) + ">") + "is at: "+ fbLocation);
        if (fbLocation.isEmpty()) return Optional.empty();
        if (fbLocation.size() == 1) return Optional.of(fbLocation.getFirst());

        throw new RuntimeException("frame_base should only ever contain a single location");
    }

    public Optional<DwarfInlined> getInlinedAttr() {
        Long inlinedVal = getAttrAsLong(DwarfAttr.inline.getValue());
        if (inlinedVal == null) return Optional.empty();

        return Optional.of(DwarfInlined.fromValue(inlinedVal.intValue()));
    }

    public Optional<DwarfForm> getFormForAttr(DwarfAttr attr) {
        Long form = getAttrForm(attr.getValue());
        if (form == null) return Optional.empty();
        //since form contains an uint16_t (llvm form type) the toIntExact will never throw an exception
        return Optional.of(DwarfForm.fromValue(Math.toIntExact(form)));
    }
}
