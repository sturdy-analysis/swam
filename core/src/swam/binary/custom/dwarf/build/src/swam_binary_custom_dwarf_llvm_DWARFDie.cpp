#include <iostream>
#include <llvm/DebugInfo/DWARF/DWARFContext.h>
#include <llvm/DebugInfo/DWARF/DWARFUnit.h>

#include "JNIHelpers.h"

// Utility function to get a llvm::DWARFDie object
llvm::DWARFDie getDie(JNIEnv *env, jobject DWARFDieobj) {
    const auto FIELDNAME = "handle";
    const auto handle = std::bit_cast<DWARFDieHandle*>(getjlongFromHandleField(env, DWARFDieobj, FIELDNAME));
    return handle->die;
}
bool AttributeShouldContainAddressValue(llvm::dwarf::Attribute attr) {
    using namespace llvm::dwarf;
    switch (attr) {
        case DW_AT_low_pc:
        case DW_AT_entry_pc:
            return true;
        default:
            return false;
    }
}

jobject getAttrAsLongFromAddressValue(const llvm::DWARFDie die, llvm::dwarf::Attribute attr, JNIEnv *env) {
    //std::cout << "gettingAttrAsLongFromAddressValue" << std::endl;
    const auto foundAttr = die.find(attr);
    if (!foundAttr.has_value()) {
        return nullptr;
    }
    const auto &A = foundAttr.value();

    if (const auto addr = A.getAsAddress()) {
        return longToLongObject(env, toJLong(*addr));
    }

    throwJavaRuntimeException(env,
        ("Attribute is not an address form: " +
         std::string(llvm::dwarf::AttributeString(attr))).c_str());
    return nullptr;
}

extern "C" {
    JNIEXPORT void JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_destroy(JNIEnv *, jclass, const jlong handle) {
        if (handle == 0) return; //do not free if cppHandle is a nullptr
        const auto wrapper = reinterpret_cast<DWARFDieHandle*>(handle);
    #ifdef DEBUG_MEMORY_MANAGEMENT
        std::cout << "Destroying DWARFDieHandle at: " << handle << std::endl;
    #endif
        delete wrapper;
    }

    JNIEXPORT jboolean JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_hasChildren(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
        return die.hasChildren();
    }

    JNIEXPORT jlongArray JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getChildHandles(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
        //Collect offsets of child-DWARFDie objects in data

        std::vector<jlong> data;
        if (die.hasChildren()) {
            for (const auto child : die.children()) {
                auto* handle = new DWARFDieHandle(child);
                data.push_back(std::bit_cast<jlong>(handle));
            }
        }
        jsize size = 0;
        size = toJSize(data.size());
        //create the java array and insert the collected offsets
        jlongArray result = env->NewLongArray(size);
        env->SetLongArrayRegion(result, 0, size, data.data());
        return result;
    }

    JNIEXPORT jint JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getTagAsInteger(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
        return die.getTag();
    }

    JNIEXPORT void JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_devTest(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
    }

    JNIEXPORT jobject JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAddressRanges(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
        // 1. Locate the Java ArrayList class and constructors
        jclass arrayListClass = env->FindClass("java/util/ArrayList");
        if (!arrayListClass) return nullptr;
        jmethodID arrayListInit = env->GetMethodID(arrayListClass, "<init>", "(I)V");
        if (!arrayListInit) return nullptr;
        jmethodID arrayListAdd = env->GetMethodID(arrayListClass, "add", "(Ljava/lang/Object;)Z");
        if (!arrayListAdd) return nullptr;
        // 2. Locate our target DWARFAddressRange record class and its constructor
        jclass rangeClass = env->FindClass("swam/binary/custom/dwarf/llvm/DWARFAddressRange");
        if (!rangeClass) return nullptr;
        // A Java 16+ Record constructor signature matches its component fields: (JJ)V
        jmethodID rangeInit = env->GetMethodID(rangeClass, "<init>", "(JJ)V");
        if (!rangeInit) return nullptr;
        // 3. Extract the ranges from LLVM
        auto expectedRanges = die.getAddressRanges();
        if (!expectedRanges) {
            // Clear the LLVM error so we don't trigger assertions/leak memory, then return empty list
            llvm::consumeError(expectedRanges.takeError());
            return env->NewObject(arrayListClass, arrayListInit, 0);
        }
        const auto &ranges = *expectedRanges;
        // 4. Instantiate the Java ArrayList with pre-allocated capacity
        jobject resultList = env->NewObject(arrayListClass, arrayListInit, static_cast<jint>(ranges.size()));
        if (!resultList) return nullptr;
        // 5. Populate the list
        for (const auto &range : ranges) {
            // Create the individual Java DWARFAddressRange instances
            jobject jRange = env->NewObject(rangeClass, rangeInit,
                                            static_cast<jlong>(range.LowPC),
                                            static_cast<jlong>(range.HighPC));
            if (!jRange) return nullptr;
            // Append to our list context
            env->CallBooleanMethod(resultList, arrayListAdd, jRange);
            env->DeleteLocalRef(jRange); // Clean local reference frames to avoid JVM table bloating
        }
        return resultList;
    }

    JNIEXPORT jobject JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getLocations(JNIEnv *env, jobject obj, jint attrVal) {
        const auto die = getDie(env, obj);
        const auto attr = intToAttribute(attrVal);
        auto LocationVectorOrErr = die.getLocations(attr);
        jclass arrayListClass = env->FindClass("java/util/ArrayList");
        if (!arrayListClass) {
            throwJavaRuntimeException(env, "could not find class java/util/ArrayList");
            return nullptr;
        }
        jmethodID arrayListConstructor = env->GetMethodID(arrayListClass, "<init>", "()V");
        if (!arrayListConstructor) {
            throwJavaRuntimeException(env, "could not find constructor for class java/util/ArrayList");
            return nullptr;
        }
        jmethodID arrayListAdd = env->GetMethodID(arrayListClass, "add", "(Ljava/lang/Object;)Z");
        if (!arrayListAdd) {
            throwJavaRuntimeException(env, "coult not find 'add' method for java/util/ArrayList");
            return nullptr;
        }
        jobject list = env->NewObject(arrayListClass, arrayListConstructor); /*creates an empty list*/
        if (!list) {
            throwJavaRuntimeException(env, "could not create java/util/ArrayList");
            return nullptr;
        }
        if (!LocationVectorOrErr) return list; /*return the empty list*/

        jclass rangeClass = env->FindClass("swam/binary/custom/dwarf/llvm/DWARFAddressRange");
        jmethodID rangeConstructor = env->GetMethodID(
            rangeClass,
            "<init>",
            "(JJ)V");

        jclass locExprClass = env->FindClass("swam/binary/custom/dwarf/llvm/DWARFLocationExpression");
        jmethodID locExprConstructor = env->GetMethodID(
            locExprClass,
            "<init>",
            "([BLswam/binary/custom/dwarf/llvm/DWARFAddressRange;)V");

        for (const auto& loc : LocationVectorOrErr.get()) {
            const auto &expr = loc.Expr;
            assert(expr.size() <= static_cast<size_t>(std::numeric_limits<jsize>::max()));
            jbyteArray exprArray = env->NewByteArray(static_cast<jsize>(expr.size()));
            env->SetByteArrayRegion(
                exprArray,
                0,
                static_cast<jsize>(expr.size()),
                reinterpret_cast<const jbyte *>(expr.data()));

            jobject rangeObj = nullptr;
            if (loc.Range.has_value())
            {
                rangeObj = env->NewObject(
                    rangeClass,
                    rangeConstructor,
                    static_cast<jlong>(loc.Range->LowPC),
                    static_cast<jlong>(loc.Range->HighPC));
            }

            jobject locExprObj = env->NewObject(
                locExprClass,
                locExprConstructor,
                exprArray,
                rangeObj);

            env->CallBooleanMethod(list, arrayListAdd, locExprObj);

            env->DeleteLocalRef(exprArray);
            if (rangeObj != nullptr) {
                env->DeleteLocalRef(rangeObj);
            }
            env->DeleteLocalRef(locExprObj);
        }
        return list;
    }

    JNIEXPORT jlong JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAttrAsDWARFDieHandle(JNIEnv *env, jobject obj, jint attrVal) {
        const auto die = getDie(env, obj);
        const auto attr = intToAttribute(attrVal);

        const auto refDie = die.getAttributeValueAsReferencedDie(attr);
        if (!refDie.isValid()) return 0;
        return std::bit_cast<jlong>(new DWARFDieHandle(refDie));
    }

    JNIEXPORT jobject JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAttrAsLong(JNIEnv *env, jobject obj, jint attrVal) {
        const auto die = getDie(env, obj);
        const auto attr = intToAttribute(attrVal);

        if (AttributeShouldContainAddressValue(attr)) { //redirect to correct function and return without extracting as unsignedconstant
            return getAttrAsLongFromAddressValue(die, attr, env);
        }

        const auto foundAttr = die.find(attr);

        //if attribute does not exist
        if (!foundAttr) {
            //throwJavaRuntimeException(env, "Attribute not found");
            return nullptr;
        }

        const auto unsignedConst = foundAttr.value().getAsUnsignedConstant();
        if (!unsignedConst) {
            //throwJavaRuntimeException(env, "UnsignedConstant could not be extracted.");
            return nullptr;
        }
        if (attr == llvm::dwarf::Attribute::DW_AT_encoding) {
            //foundAttr.value().
        }
        return longToLongObject(env, toJLong(unsignedConst.value()));
    }

    JNIEXPORT jstring JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAttrAsString(JNIEnv *env, jobject obj, jint attrVal) {
        const auto die = getDie(env, obj);
        const auto attr = intToAttribute(attrVal);
        const auto foundAttr = die.find(attr);
        if (!foundAttr) return nullptr;

        return env->NewStringUTF(foundAttr->getAsCString().get());
    }

    JNIEXPORT jint JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAddrSizeFromUnit(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
        return die.getDwarfUnit()->getAddressByteSize();
    }

    JNIEXPORT jlong JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getOffset(JNIEnv *env, jobject obj) {
        const auto die = getDie(env, obj);
        return toJLong(die.getOffset());
    }
    JNIEXPORT jboolean JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAttrAsBoolean(JNIEnv *env, jobject obj, jint attrVal) {
        const auto die = getDie(env, obj);
        const auto attr = intToAttribute(attrVal);
        if (const auto value = die.find(attr);
            value.has_value()) {
            return true;
        }
        return false;
    }
    JNIEXPORT jobject JNICALL Java_swam_binary_custom_dwarf_llvm_DWARFDie_getAttrForm(JNIEnv *env, jobject obj, jint attrVal) {
        const auto die = getDie(env, obj);
        const auto attr = intToAttribute(attrVal);
        auto formValue = die.find(attr);

        if (!formValue.has_value()) return nullptr;

        return longToLongObject(env, toJLong(formValue->getForm()));
    }
} /* extern "C" */