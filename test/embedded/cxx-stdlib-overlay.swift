// Check that the CxxStdlib overlay (and not just the underlying Clang `std`
// module) is available in Embedded Swift.

// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend %s -enable-experimental-feature Embedded -cxx-interoperability-mode=default -wmo -c -o %t/main.o
// RUN: %target-clang %target-clang-resource-dir-opt %t/main.o -lc++ %target-embedded-posix-shim -o %t/a.out -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_Embedded

import CxxStdlib

// String(std.string) and std.string.append(_:) are provided by the overlay.
let s = std.string("hello from std::string")
print(String(s))
// CHECK: hello from std::string

var v = std.string("abc")
v.append(std.string("def"))
print(String(v))
// CHECK-NEXT: abcdef
