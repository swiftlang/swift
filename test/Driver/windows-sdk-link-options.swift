// UNSUPPORTED: linker_overridden

// The location of the Windows SDK and of the Visual C++ tools is forwarded to
// the frontend (for the ClangImporter) and to the clang linker driver (for the
// import library search paths). This is required when cross-compiling to
// Windows from a non-Windows host, where clang cannot discover them.

// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -windows-sdk-root /WinSDK -windows-sdk-version 10.0.22621.0 \
// RUN:   -visualc-tools-root /VC -visualc-tools-version 14.40.33807 \
// RUN:   -module-name main %s 2>&1 | %FileCheck %s

// CHECK: {{(bin/)?}}swift{{(-frontend|c)?(\.exe)?"?}} -frontend -c
// CHECK-SAME: -windows-sdk-root {{[^ ]*}}WinSDK
// CHECK-SAME: -windows-sdk-version 10.0.22621.0
// CHECK-SAME: -visualc-tools-root {{[^ ]*}}VC
// CHECK-SAME: -visualc-tools-version 14.40.33807
// CHECK-SAME: -o [[OBJECTFILE:[^ ]+]]

// CHECK: clang{{(\.exe)?"? }}
// CHECK-SAME: -Xmicrosoft-windows-sdk-root {{[^ ]*}}WinSDK
// CHECK-SAME: -Xmicrosoft-windows-sdk-version 10.0.22621.0
// CHECK-SAME: -Xmicrosoft-visualc-tools-root {{[^ ]*}}VC
// CHECK-SAME: -Xmicrosoft-visualc-tools-version 14.40.33807
// CHECK-SAME: [[OBJECTFILE]]
// CHECK-SAME: -o main.exe

// Without the options, nothing is forwarded to the linker.
// RUN: %swiftc_driver -sdk "" -driver-print-jobs -target x86_64-unknown-windows-msvc \
// RUN:   -module-name main %s 2>&1 | %FileCheck %s -check-prefix NO-SDK

// NO-SDK: clang{{(\.exe)?"? }}
// NO-SDK-NOT: -Xmicrosoft-
// NO-SDK: -o main.exe
