// A client that inlines accessor bodies from a library's .swiftinterface gets
// the same abort behavior as the library's own copies: the interface keeps the
// `_modify` spelling, and the spelling decides whether the code after the
// `yield` runs when the access is aborted.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/iface)
// RUN: split-file %s %t

// RUN: %target-build-swift-dylib(%t/%target-library-name(Library)) \
// RUN:     -enable-library-evolution -swift-version 5 -module-name Library \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     -emit-module-interface-path %t/iface/Library.swiftinterface \
// RUN:     %t/Library.swift
// RUN: %target-swift-frontend -compile-module-from-interface \
// RUN:     %t/iface/Library.swiftinterface -module-name Library \
// RUN:     -o %t/iface/Library.swiftmodule

// RUN: %target-build-swift -Onone -I %t/iface -L %t -lLibrary \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     %t/main.swift -o %t/main-Onone %target-rpath(%t)
// RUN: %target-codesign %t/main-Onone %t/%target-library-name(Library)
// RUN: %target-run %t/main-Onone %t/%target-library-name(Library) | %FileCheck %s

// RUN: %target-build-swift -O -I %t/iface -L %t -lLibrary \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN:     %t/main.swift -o %t/main-O %target-rpath(%t)
// RUN: %target-codesign %t/main-O %t/%target-library-name(Library)
// RUN: %target-run %t/main-O %t/%target-library-name(Library) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_CoroutineAccessors
// UNSUPPORTED: use_os_stdlib
// UNSUPPORTED: back_deployment_runtime

//--- Library.swift

public struct S {
  @usableFromInline var x = 0
  public init() {}
  @inlinable public var legacy: Int {
    get { x }
    _modify { yield &x; print("legacy post") }
  }
  @inlinable public var modern: Int {
    get { x }
    yielding mutate { yield &x; print("modern post") }
  }
  public var opaqueLegacy: Int {
    get { x }
    _modify { yield &x; print("opaqueLegacy post") }
  }
}

//--- main.swift

import Library

struct E: Error {}
func fail(_ x: inout Int) throws { x += 1; throw E() }

var s = S()
do { try fail(&s.legacy) } catch { print("legacy threw") }
// CHECK:      legacy threw
do { try fail(&s.modern) } catch { print("modern threw") }
// CHECK-NEXT: modern post
// CHECK-NEXT: modern threw
do { try fail(&s.opaqueLegacy) } catch { print("opaqueLegacy threw") }
// CHECK-NEXT: opaqueLegacy threw
print(s.legacy)
// CHECK-NEXT: 3
