// RUN: %target-swift-frontend -emit-ir -parse-as-library %s | %FileCheck %s

// The runtime defines _swift_stdlib_immortalize with the Swift calling
// convention. Make sure that callers going through SwiftShims agree with it,
// otherwise the signatures don't match on targets like WebAssembly.
// https://github.com/swiftlang/swift/issues/94614

import SwiftShims

public func immortalize(_ object: UnsafeMutableRawPointer) {
  _swift_stdlib_immortalize(object)
}

// CHECK: call swiftcc void @_swift_stdlib_immortalize(ptr
// CHECK: declare {{.*}}swiftcc void @_swift_stdlib_immortalize(ptr
