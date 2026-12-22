// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-silgen","original":"1df78382","signature":"copyBorrowedYieldsIntoTemporary(swift::Lowering::SILGenFunction&, swift::SILLocation, llvm::ArrayRef<swift::Lowering::ManagedValue>&, swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::Initialization*)","signatureAssert":"Assertion failed: (!empty()), function front","signatureNext":"CoroutineAccessorComponent::project"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature CoroutineAccessors -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_CoroutineAccessors
// REQUIRES: swift_feature_NewMoveChecker
class a<b> {
  init(_: b) {
  }
  subscript(c: Int) -> b {
    _read {
    }
  }
}
class d<e>: a<(e, e)> {
  override subscript(c: Int) -> (e, e) {
    _read {
    }
  }
}
class f: d<Int> {
}
struct g {
  var h: Int
}
struct i<n> {
  var j: n
}
func k(
  l: i<g>
) {
  let h = l.j.h
  let m = f((h, 1))
  m[0]
}
