// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// RUN: %target-typecheck-verify-swift %{pimpl} -Wwarning PerformanceHints
// RUN: %target-swift-frontend %s %{pimpl} -typecheck -Wwarning PerformanceHints \
// RUN:   -diagnostic-style llvm 2>&1 | %FileCheck %s --implicit-check-not=__swiftmacro

// Performance hints about the generated declarations are silenced; those
// about the user's own declarations stay.

// CHECK: PerformanceHints.swift:[[@LINE+11]]:{{[0-9]+}}: warning: Performance: 'delegate' uses an existential
// CHECK: PerformanceHints.swift:[[@LINE+14]]:{{[0-9]+}}: warning: Performance: 'delegate' uses an existential

protocol Delegate {}

// Hints about the owner aren't under test and may change with the group.
@diagnose(PerformanceHints, as: ignored, reason: "not under test")
final class Owner { var pImpl: UnsafeMutableRawPointer? }

@Pimpl(copyable: true)
extension Owner {
  var delegate: any Delegate // expected-warning {{Performance: 'delegate' uses an existential}}
  var count: Int = 0
}

func make(_ delegate: any Delegate) -> Owner { // expected-warning {{Performance: 'delegate' uses an existential}}
  let owner = Owner()
  owner.pImpl = Owner.allocatePimpl(delegate: delegate)
  return owner
}
