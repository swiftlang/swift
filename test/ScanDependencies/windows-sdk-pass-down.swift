// Verify that a Swift dependency scan propagates the location of the Windows
// SDK and of the Visual C++ tools into the -compile-module-from-interface
// command for each swiftinterface dependency. They cannot be discovered when
// cross-compiling for Windows from another host, and are needed to import the
// C runtime and Windows SDK modules.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/inputs)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name A -o %t/inputs/A.swiftmodule \
// RUN:   -emit-module-interface-path %t/inputs/A.swiftinterface \
// RUN:   -enable-library-evolution -swift-version 5 %t/A.swift
// RUN: rm %t/inputs/A.swiftmodule

// RUN: %target-swift-frontend -scan-dependencies -module-load-mode prefer-interface \
// RUN:   %t/main.swift -o %t/deps.json -I %t/inputs \
// RUN:   -windows-sdk-root %t/WinSDK -windows-sdk-version 10.0.26100 \
// RUN:   -visualc-tools-root %t/VC -visualc-tools-version 14.44.17.14
// RUN: %{python} %S/../CAS/Inputs/BuildCommandExtractor.py %t/deps.json A > %t/A.cmd
// RUN: %FileCheck %s -input-file=%t/A.cmd

// CHECK: "-windows-sdk-root"
// CHECK-NEXT: "{{.*}}WinSDK"
// CHECK-NEXT: "-windows-sdk-version"
// CHECK-NEXT: "10.0.26100"
// CHECK-NEXT: "-visualc-tools-root"
// CHECK-NEXT: "{{.*}}VC"
// CHECK-NEXT: "-visualc-tools-version"
// CHECK-NEXT: "14.44.17.14"

//--- A.swift
public func a() {}

//--- main.swift
import A
