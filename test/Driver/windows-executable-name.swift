// UNSUPPORTED: linker_overridden

// Executables for Windows are named with the `.exe` extension by default,
// which the linker does not add on its own when the output name has none.

// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -module-name main %s 2>&1 | %FileCheck %s -check-prefix EXE
// EXE: -o main.exe{{ *$}}

// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -module-name main -emit-library %s 2>&1 | %FileCheck %s -check-prefix DLL
// DLL: -o main.dll{{ *$}}

// An explicitly named output is used as is.
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -module-name main -o program %s 2>&1 | %FileCheck %s -check-prefix EXPLICIT
// EXPLICIT: -o program{{ *$}}
