// The module hash and the autolink entries are only read from object files:
// the hash by incremental LLVM codegen on the next build, the autolink entries
// by swift-autolink-extract before linking. Both are marked so that linkers
// drop them from linked images.

// RUN: %empty-directory(%t)

// RUN: %swift -target x86_64-unknown-linux-gnu -parse-stdlib -module-name main -lfoo -emit-ir %s -o - | %FileCheck %s --check-prefix=IR
// IR: @_swift1_autolink_entries = private constant {{.*}} section ".swift1_autolink_entries", {{.*}} !exclude ![[EXCLUDE:[0-9]+]]
// IR: ![[EXCLUDE]] = !{}

// RUN: %swift -target x86_64-unknown-linux-gnu -parse-stdlib -module-name main -lfoo -c %s -o %t/elf.o
// RUN: %llvm-readelf -S %t/elf.o | %FileCheck %s --check-prefix=ELF
// ELF-DAG: .swift_modhash PROGBITS {{.*}} RE {{.*}}
// ELF-DAG: .swift1_autolink_entries PROGBITS {{.*}} RE {{.*}}

// RUN: %swift -target wasm32-unknown-wasip1 -parse-stdlib -module-name main -lfoo -c %s -o %t/wasm.o
// RUN: llvm-readobj --sections %t/wasm.o | %FileCheck %s --check-prefix=WASM
// WASM:      Name: .swift_modhash
// WASM-NEXT: Flags [ (0x1)
// WASM-NEXT:   EXCLUDE (0x1)
// WASM-NEXT: ]
// WASM:      Name: .swift1_autolink_entries
// WASM-NEXT: Flags [ (0x1)
// WASM-NEXT:   EXCLUDE (0x1)
// WASM-NEXT: ]

// RUN: %swift -target x86_64-unknown-windows-msvc -parse-stdlib -module-name main -c %s -o %t/coff.o
// RUN: llvm-readobj --sections %t/coff.o | %FileCheck %s --check-prefix=COFF
// COFF:      Name: .sw5hash
// COFF:      Characteristics [
// COFF:        IMAGE_SCN_LNK_REMOVE
// COFF:      ]

// REQUIRES: CODEGENERATOR=X86
// REQUIRES: CODEGENERATOR=WebAssembly

public func f() {}
