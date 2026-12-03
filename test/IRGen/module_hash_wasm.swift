// Incremental LLVM codegen reads the module hash back from the previous object
// file. On Wasm the hash lives in a custom section, so it can be found there.

// RUN: %empty-directory(%t)
// RUN: %swift -target wasm32-unknown-wasip1 -parse-stdlib -module-name main -c %s -o %t/main.o -Xllvm -debug-only=irgen 2>&1 | %FileCheck %s --check-prefix=INITIAL
// RUN: %swift -target wasm32-unknown-wasip1 -parse-stdlib -module-name main -c %s -o %t/main.o -Xllvm -debug-only=irgen 2>&1 | %FileCheck %s --check-prefix=SAME

// INITIAL: main.o: MD5=[[MD5:[0-9a-f]+]]
// INITIAL-NOT: prev MD5

// SAME: main.o: MD5=[[MD5:[0-9a-f]+]]
// SAME: main.o: prev MD5=[[MD5]] skipping

// REQUIRES: asserts
// REQUIRES: CODEGENERATOR=WebAssembly

public func f() {}
