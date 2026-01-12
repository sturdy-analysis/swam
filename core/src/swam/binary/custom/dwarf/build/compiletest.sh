#!/bin/bash
# Usage: ./compiletest.sh <C_FILE>

if [ -z "$1" ]; then
    echo "Usage: $0 <C_FILE>"
    exit 1
fi

C_FILE="$1"
OBJ_FILE="${C_FILE%.c}.o"
LOG_FILE="${C_FILE%.c}.log"

clang "src/$C_FILE" \
    --target=wasm32 \
    --no-standard-libraries \
    -O3 -g -gdwarf-5 -fstandalone-debug \
    -Wl,--allow-undefined,--export-all,--no-gc-sections \
    -c -o "$OBJ_FILE"

llvm-dwarfdump "$OBJ_FILE" > "$LOG_FILE"

echo "Compiled $C_FILE to $OBJ_FILE and dumped DWARF to $LOG_FILE"