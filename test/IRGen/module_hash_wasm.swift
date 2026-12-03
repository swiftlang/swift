// RUN: %empty-directory(%t)
// RUN: %swift -target x86_64-unknown-linux-gnu -parse-stdlib -emit-object -o %t/elf.o %s
// RUN: %llvm-strings %t/elf.o | %FileCheck %s --check-prefix=ELF
// RUN: %swift -target wasm32-unknown-wasip1 -parse-stdlib -emit-object -o %t/wasm.o %s
// RUN: %llvm-strings %t/wasm.o | %FileCheck %s --check-prefix=WASM --allow-empty

// REQUIRES: CODEGENERATOR=X86
// REQUIRES: CODEGENERATOR=WebAssembly

// The module hash used by incremental LLVM codegen is emitted on ELF, but not
// on Wasm, where the linker can't strip it and it can't be read back.

// ELF: .swift_modhash
// WASM-NOT: swift_modhash

public func f() {}
