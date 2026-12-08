// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %t/swiftMod.swift -module-name SwiftMod -clang-header-expose-decls=all-public -typecheck -verify -emit-clang-header-path %t/swiftMod.h -I %t -enable-experimental-cxx-interop -Xcc -DFIRSTPASS -enable-experimental-feature CxxExistentialInterop

// RUN: %target-swift-ide-test -print-module -module-to-print=SwiftToCxxTest -I %t -source-filename=x -enable-experimental-cxx-interop -Xcc -DSWIFT_CXX_INTEROP_HIDE_SWIFT_ERROR -Xcc -DSWIFT_CXX_INTEROP_HIDE_STL_OVERLAY -enable-experimental-feature CxxExistentialInterop | %FileCheck --check-prefix=INTERFACE %s

// RUN: %target-interop-build-swift %t/swiftMod.swift -o %t/any-execution -module-name SwiftMod -I %t -g -DSECOND_PASS -Xcc -DSWIFT_CXX_INTEROP_HIDE_SWIFT_ERROR -enable-experimental-feature CxxExistentialInterop

// RUN: %target-codesign %t/any-execution
// RUN: %target-run %t/any-execution | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CxxExistentialInterop

// UNSUPPORTED: OS=windows-msvc

//--- header.h
#ifndef FIRSTPASS
#include "swiftMod.h"

// The bare Any wrapper maps to Swift's Any, so metatypes, errors, and
// other payloads without protocol wrappers round-trip through it.
inline swift::Any passThroughAny(const swift::Any &a) {
  auto copy = a;
  return copy;
}

// INTERFACE: func passThroughAny(_ a: swift.`Any`) -> swift.`Any`

#endif

//--- module.modulemap
module SwiftToCxxTest {
    header "header.h"
    requires cplusplus
}

//--- swiftMod.swift
import SwiftToCxxTest

public struct Dummy {
  var x: Int
  public init(x: Int) { self.x = x }
}

#if SECOND_PASS

enum E: Error { case a }

let t: Any = Int.self
print("meta: \(passThroughAny(t))")
print("meta-cast: \((passThroughAny(t) as? Any.Type) != nil)")

let e: Any = E.a
print("error: \(passThroughAny(e))")

let d: Any = Dummy(x: 7)
print("struct: \((passThroughAny(d) as? Dummy)?.x ?? -1)")

#endif

// CHECK: meta: Int
// CHECK-NEXT: meta-cast: true
// CHECK-NEXT: error: a
// CHECK-NEXT: struct: 7

// expected-no-diagnostics
