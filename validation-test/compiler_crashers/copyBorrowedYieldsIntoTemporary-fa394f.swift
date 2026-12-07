// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors"],"kind":"emit-silgen","signature":"copyBorrowedYieldsIntoTemporary(swift::Lowering::SILGenFunction&, swift::SILLocation, llvm::ArrayRef<swift::Lowering::ManagedValue>&, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::Initialization*)","signatureAssert":"Assertion failed: (!empty()), function front","signatureNext":"CoroutineAccessorComponent::project"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature CoroutineAccessors %s
// REQUIRES: swift_feature_CoroutineAccessors
class a<b> {
  var c: b {
    yielding borrow {
    }
  }
}
class d<e>: a<(e, Int)> {
  override var c: (e, Int) {
    yielding borrow {
    }
  }
}
class f: d<Int> {
}
func h(g: f) {
  g.c
}
