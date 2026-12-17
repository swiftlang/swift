// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::PreparedArguments::copy(swift::Lowering::SILGenFunction&, swift::SILLocation) const","signatureAssert":"Assertion failed: (params[i].getValueOwnership() != ValueOwnership::Owned && \"a consuming argument would be consumed more than once\"), function copy","signatureNext":"MaterializeToTemporaryComponent::clone"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public struct S {
  @inlinable public subscript(b: sending S) -> S {
    get {
      self
    }
    set {
    }
  }
}
