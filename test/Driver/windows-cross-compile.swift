// The Microsoft linker and librarian (`link.exe`, `lib.exe`) are only
// available on Windows. When targeting Windows from another host, the driver
// uses lld (`lld-link`) instead.
// UNSUPPORTED: OS=windows-msvc
// UNSUPPORTED: linker_overridden

// -- Executables and dynamic libraries are linked through clang with lld.
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -module-name main %s 2>&1 | %FileCheck %s -check-prefix EXE
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target aarch64-unknown-windows-msvc \
// RUN:   -module-name main -emit-library %s 2>&1 | %FileCheck %s -check-prefix DLL

// EXE: swift
// EXE: -o [[OBJECTFILE:[^ ]+]]
// EXE: clang{{"? }}-target x86_64-unknown-windows-msvc -fuse-ld=lld
// EXE-SAME: -nostartfiles
// EXE-SAME: [[OBJECTFILE]]
// EXE-SAME: -o main.exe

// DLL: swift
// DLL: -o [[OBJECTFILE:[^ ]+]]
// DLL: clang{{"? }}-target aarch64-unknown-windows-msvc -shared -fuse-ld=lld
// DLL-SAME: [[OBJECTFILE]]
// DLL-SAME: -o main.dll

// -- An explicitly requested linker is respected.
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -use-ld=lld-link -module-name main %s 2>&1 | %FileCheck %s -check-prefix EXPLICIT
// EXPLICIT: clang{{"? }}
// EXPLICIT-SAME: -fuse-ld=lld-link

// -- Static libraries are created with `lld-link /lib`.
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -module-name main -emit-library -static %s 2>&1 | %FileCheck %s -check-prefix STATIC
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -use-ld=lld -module-name main -emit-library -static %s 2>&1 | %FileCheck %s -check-prefix STATIC

// STATIC: swift
// STATIC: -o [[OBJECTFILE:[^ ]+]]
// STATIC-NEXT: lld-link{{"?}} /lib -nologo
// STATIC-SAME: [[OBJECTFILE]]
// STATIC-SAME: /OUT:{{[^ ]*}}main.lib

// -- The tools directory is searched for the linker and the librarian.
// RUN: %empty-directory(%t/toolchain)
// RUN: touch %t/toolchain/lld-link
// RUN: chmod +x %t/toolchain/lld-link
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -tools-directory %t/toolchain -module-name main %s 2>&1 \
// RUN:   | %FileCheck %s -check-prefix TOOLS-EXE
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -tools-directory %t/toolchain -module-name main -emit-library -static %s 2>&1 \
// RUN:   | %FileCheck %s -check-prefix TOOLS-STATIC

// TOOLS-EXE: clang{{"? }}
// TOOLS-EXE-SAME: -fuse-ld=lld -B {{[^ ]*}}toolchain
// TOOLS-EXE-SAME: -o main.exe

// TOOLS-STATIC: toolchain/lld-link{{"?}} /lib -nologo
