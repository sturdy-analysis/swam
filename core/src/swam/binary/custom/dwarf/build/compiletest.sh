clang src/test.c --target=wasm32 --no-standard-libraries -O3 -g -gdwarf-5 -fstandalone-debug -Wl,--allow-undefined,--export-all,--no-gc-sections -c
llvm-dwarfdump test.o > testdump2.log