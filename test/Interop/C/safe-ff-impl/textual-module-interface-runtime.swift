// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: executable_test

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The safe implementation's mangled Swift name. Every call below must use it.
// DEFINE: %{safe-impl}=$s4Impl8sum_spanys5Int32Vs4SpanVyADGF

// Build Impl.swift with the feature on, into an object file and a textual
// interface (#95189). Put the binary module and the private interface in
// another directory, so that clients searching %t/iface load Impl from its
// public interface.
// RUN: %empty-directory(%t/iface)
// RUN: %empty-directory(%t/other)
// RUN: %target-build-swift %t/Impl.swift -I %t -target %target-swift-6.2-abi-triple -swift-version 5 \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir -parse-as-library \
// RUN:   -module-name Impl -enable-library-evolution -emit-module -emit-module-path %t/other/Impl.swiftmodule \
// RUN:   -emit-module-interface-path %t/iface/Impl.swiftinterface \
// RUN:   -emit-private-module-interface-path %t/other/Impl.private.swiftinterface -c -o %t/impl.o

// Build Client.swift against the interface, with the feature off and on. Each
// time, check from the IR that it calls the safe implementation directly, with
// the Swift calling convention, and never references the C function
// `sum_span`. Then link it against impl.o and run it.
// RUN: %target-build-swift %t/Client.swift -I %t -I %t/iface -module-cache-path %t/mcp \
// RUN:   -target %target-swift-6.2-abi-triple -emit-ir -o - \
// RUN:   | %FileCheck %s --check-prefix=IR -DSAFE_IMPL=%{safe-impl} --implicit-check-not=@sum_span
// RUN: %target-build-swift %t/Client.swift -I %t -I %t/iface -module-cache-path %t/mcp \
// RUN:   -target %target-swift-6.2-abi-triple %t/impl.o -o %t/a-safe-ff-impl-disabled.out
// RUN: %target-codesign %t/a-safe-ff-impl-disabled.out
// RUN: %target-run %t/a-safe-ff-impl-disabled.out

// RUN: %target-build-swift %t/Client.swift -I %t -I %t/iface -module-cache-path %t/mcp \
// RUN:   -target %target-swift-6.2-abi-triple -emit-ir -o - \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir \
// RUN:   | %FileCheck %s --check-prefix=IR -DSAFE_IMPL=%{safe-impl} --implicit-check-not=@sum_span
// RUN: %target-build-swift %t/Client.swift -I %t -I %t/iface -module-cache-path %t/mcp \
// RUN:   -target %target-swift-6.2-abi-triple %t/impl.o -o %t/a-safe-ff-impl.out \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir
// RUN: %target-codesign %t/a-safe-ff-impl.out
// RUN: %target-run %t/a-safe-ff-impl.out

// IR: call swiftcc i32 @"[[SAFE_IMPL]]"

//--- module.modulemap
module CHeader {
  header "header.h"
}

//--- header.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((__noescape__))

// `restrict`, so that the implementation takes a `Span<CInt>`, like the
// safe wrapper.
int sum_span(const int *__restrict__ _Nonnull __counted_by(len) __noescape x, int len);

//--- Impl.swift
import CHeader

@c @implementation
public func sum_span(_ x: Span<CInt>) -> CInt {
  var total: CInt = 0
  for i in x.indices { total += x[i] }
  return total
}

//--- Client.swift
// This file loads Impl from its textual interface, and calls the safe
// implementation directly rather than through C, both unqualified and
// qualified with the module's name. The IR checks at the top of this test
// check that.
//
// It intentionally doesn't import CHeader. If it did, the `_SwiftifyImport`
// safe wrapper for the C function `sum_span` would also be visible, with the
// same signature, and the unqualified call would also depend on which of the
// two overload resolution picks. textual-module-interface.swift tests that
// case.

import StdlibUnittest
import Impl

var Suite = TestSuite("SafeImplementationFromTextualInterfaceRuntime")

Suite.test("Span/basic") {
  let arr: [CInt] = [1, 2, 3, 4, 5]
  expectEqual(sum_span(arr.span), 15)
  expectEqual(Impl.sum_span(arr.span), 15)
}

Suite.test("Span/empty") {
  let arr: [CInt] = []
  expectEqual(sum_span(arr.span), 0)
  expectEqual(Impl.sum_span(arr.span), 0)
}

runAllTests()
