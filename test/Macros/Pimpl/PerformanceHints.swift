// REQUIRES: swift_swift_parser

// RUN: %target-typecheck-verify-swift -plugin-path %swift-plugin-dir -Wwarning PerformanceHints
// RUN: %target-swift-frontend -typecheck %s -plugin-path %swift-plugin-dir -Wwarning PerformanceHints \
// RUN:   -diagnostic-style llvm 2>&1 | %FileCheck %s --implicit-check-not=__swiftmacro

// Performance hints about the generated declarations are silenced; those
// about the user's own declarations stay.

// CHECK: PerformanceHints.swift:[[@LINE+9]]:{{[0-9]+}}: warning: Performance: 'delegate' uses an existential
// CHECK: PerformanceHints.swift:[[@LINE+12]]:{{[0-9]+}}: warning: Performance: 'delegate' uses an existential

protocol Delegate {}

final class Owner { var pImpl: UnsafeMutableRawPointer? }

@Pimpl
extension Owner {
  var delegate: any Delegate // expected-warning {{Performance: 'delegate' uses an existential}}
  var count: Int = 0
}

func make(_ delegate: any Delegate) -> Owner { // expected-warning {{Performance: 'delegate' uses an existential}}
  let owner = Owner()
  owner.initPimpl(delegate: delegate)
  return owner
}
