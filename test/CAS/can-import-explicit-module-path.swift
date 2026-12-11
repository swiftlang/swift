/// Check that a dependency scan for compilation caching can resolve canImport
/// of a module given by -swift-module-file as a path, which the scanner loads
/// from the file system.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -module-name A -parse-stdlib %t/A.swift -o %t/A.swiftmodule

// RUN: %target-swift-frontend -scan-dependencies -module-name Test -module-cache-path %t/clang-module-cache \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   %t/main.swift -o %t/deps.json -swift-version 5 -cache-compile-job -cas-path %t/cas \
// RUN:   -swift-module-file=A=%t/A.swiftmodule

// RUN: %{python} %S/../../utils/swift-build-modules.py --cas %t/cas %swift_frontend_plain %t/deps.json -o %t/Test.cmd
// RUN: %FileCheck %s --input-file=%t/Test.cmd
// CHECK:      "-module-can-import"
// CHECK-NEXT: "A"

// RUN: %target-swift-frontend-plain \
// RUN:   -typecheck -cache-compile-job -cas-path %t/cas \
// RUN:   -swift-version 5 \
// RUN:   -disable-implicit-string-processing-module-import -disable-implicit-concurrency-module-import -parse-stdlib \
// RUN:   -module-name Test -swift-module-file=A=%t/A.swiftmodule \
// RUN:   %t/main.swift @%t/Test.cmd

//--- A.swift
public func a() {}

//--- main.swift
#if canImport(A)
import A

func test() {
  a()
}
#else
#error("A must be importable")
#endif
