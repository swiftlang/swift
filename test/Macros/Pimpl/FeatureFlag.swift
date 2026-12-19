// REQUIRES: swift_swift_parser

// RUN: %target-typecheck-verify-swift -plugin-path %swift-plugin-dir

// `@Pimpl` requires the PimplMacro experimental feature. Without it the
// macro doesn't expand: the properties stay stored properties, which an
// extension can't have, and there are no generated members.

final class Owner {
  var pImpl: UnsafeMutableRawPointer?
}

@Pimpl // expected-error {{'@Pimpl' is an experimental feature; use '-enable-experimental-feature PimplMacro'}}
extension Owner {
  var count: Int = 0 // expected-error {{extensions must not contain stored properties}}
}

final class QualifiedOwner {
  var pImpl: UnsafeMutableRawPointer?
}

@Swift.Pimpl // expected-error {{'@Swift.Pimpl' is an experimental feature; use '-enable-experimental-feature PimplMacro'}}
extension QualifiedOwner {
  var count: Int = 0 // expected-error {{extensions must not contain stored properties}}
}

func use() {
  _ = Owner.allocatePimpl() // expected-error {{type 'Owner' has no member 'allocatePimpl'}}
}
