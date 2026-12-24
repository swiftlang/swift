// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl
// REQUIRES: executable_test

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Build impl.swift with the feature on, into an object file and an importable
// module. Emit the module's source info too, as the driver does by default
// (#95191).
// RUN: %target-build-swift %t/impl.swift -I %t -target %target-swift-6.2-abi-triple \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir -parse-as-library \
// RUN:   -module-name Impl -emit-module -emit-module-path %t/Impl.swiftmodule \
// RUN:   -emit-module-source-info-path %t/Impl.swiftsourceinfo -c -o %t/impl.o

// Build caller.swift, which imports Impl, with the feature off and on. Each
// time, check from the IR that it calls the safe implementation directly, with
// the Swift calling convention, and never references the C function
// `span_sum`. Then link it against impl.o and run it. How the safe
// implementation is called must not depend on how its caller is compiled.
// RUN: %target-build-swift %t/caller.swift -I %t -target %target-swift-6.2-abi-triple -emit-ir -o - \
// RUN:   | %FileCheck %s --check-prefix=IR --implicit-check-not=@span_sum
// RUN: %target-build-swift %t/caller.swift -I %t -target %target-swift-6.2-abi-triple %t/impl.o -o %t/a-safe-ff-impl-disabled.out
// RUN: %target-codesign %t/a-safe-ff-impl-disabled.out
// RUN: %target-run %t/a-safe-ff-impl-disabled.out

// RUN: %target-build-swift %t/caller.swift -I %t -target %target-swift-6.2-abi-triple -emit-ir -o - \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir \
// RUN:   | %FileCheck %s --check-prefix=IR --implicit-check-not=@span_sum
// RUN: %target-build-swift %t/caller.swift -I %t -target %target-swift-6.2-abi-triple %t/impl.o -o %t/a-safe-ff-impl.out \
// RUN:   -enable-experimental-feature SafeForeignFunctionImpl -plugin-path %swift-plugin-dir
// RUN: %target-codesign %t/a-safe-ff-impl.out
// RUN: %target-run %t/a-safe-ff-impl.out

// IR: call swiftcc i32 @"$s4Impl8span_sumys5Int32Vs4SpanVyADGF"

//--- module.modulemap
module CHeader {
  header "header.h"
}

//--- header.h
#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __noescape __attribute__((__noescape__))

// `restrict`, so that the implementation takes a `Span<CInt>`, like the
// safe wrapper.
int span_sum(const int *__restrict__ _Nonnull __counted_by(len) __noescape x, int len);

//--- impl.swift
import CHeader

@c @implementation
public func span_sum(_ x: Span<CInt>) -> CInt {
  var total: CInt = 0
  for i in x.indices { total += x[i] }
  return total
}

//--- caller.swift
// This file imports Impl, so it can see the safe implementation, and calls it
// directly rather than through C. The IR checks at the top of this test check
// that.
//
// It intentionally doesn't import CHeader. If it did, the `_SwiftifyImport`
// safe wrapper for the C function `span_sum` would also be visible, with the
// same signature, and the call would also depend on which of the two overload
// resolution picks. direct-call.swift tests that case.

import StdlibUnittest
import Impl

var Suite = TestSuite("SafeImplementationDirectCallRuntime")

Suite.test("Span/basic") {
  let arr: [CInt] = [1, 2, 3, 4, 5]
  expectEqual(span_sum(arr.span), 15)
}

Suite.test("Span/empty") {
  let arr: [CInt] = []
  expectEqual(span_sum(arr.span), 0)
}

runAllTests()
