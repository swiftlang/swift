// {"extraArgs":["-O","-enable-experimental-feature","Lifetimes","-enable-experimental-feature","AddressableTypes","-enable-experimental-feature","ExtendedSpecializedAttribute"],"kind":"emit-sil","signature":"swift::trySpecializeApplyOfGeneric(swift::SILOptFunctionBuilder&, swift::ApplySite, llvm::SmallSetVector<swift::SILInstruction*, 8u>&, llvm::SmallVectorImpl<swift::SILFunction*>&, swift::OptRemark::Emitter&, bool)","signatureAssert":"Assertion failed: (ReInfo.getSpecializedType() == SpecializedF->getLoweredFunctionType() && \"Previously specialized function does not match expected type.\"), function lookupSpecialization","signatureNext":"specializeAppliesInFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-experimental-feature Lifetimes -enable-experimental-feature AddressableTypes -enable-experimental-feature ExtendedSpecializedAttribute %s
// REQUIRES: swift_feature_AddressableTypes
// REQUIRES: swift_feature_ExtendedSpecializedAttribute
// REQUIRES: swift_feature_Lifetimes
class a {
}
@propertyWrapper
struct b {
  let c: String
  let d: a
  var wrappedValue: Int {
    0
  }
}
let e = a()
enum f {
  @b(c: "", d: e)
  static var g
}
struct h<i>: ~Escapable {
  var r: Int
  @_lifetime(j)
  init<k>(s j: borrowing k, r: Int) {
    self.r = r
  }
  func l() -> Int {
    r
  }
}
@_addressableForDependencies
@specialized(where i == Int)
struct m<i> {
  var n: i
  var o: h<i> {
    h(s: self, r: f.g)
  }
}
public func p(q: Int) -> Int {
  let t = m(n: q)
  return t.o.l()
}
