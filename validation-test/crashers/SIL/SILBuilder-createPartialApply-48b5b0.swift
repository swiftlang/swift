// {"extraArgs":["-O","-enable-experimental-feature","OnceFunctions"],"kind":"emit-sil","original":"76ceead3","signature":"swift::SILBuilder::createPartialApply(swift::SILLocation, swift::SILValue, swift::SubstitutionMap, llvm::ArrayRef<swift::SILValue>, swift::ParameterConvention, swift::SILFunctionTypeIsolation, std::__1::optional<swift::ExecutionSemantics>, swift::PartialApplyInst::OnStackKind, swift::StackAllocationIsNested_t, swift::GenericSpecializationInformation const*, std::__1::optional<llvm::ArrayRef<swift::SILLocation>>)","signatureAssert":"Assertion failed: (OnStack == PartialApplyInst::OnStackKind::OnStack || llvm::all_of(Args, [](SILValue value) { return value->getOwnershipKind().isCompatibleWith( OwnershipKind::Owned); }) && \"Must have an owned compatible object\"), function createPartialApply","signatureNext":"SILCloner::visitPartialApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O -enable-experimental-feature OnceFunctions %s
// REQUIRES: swift_feature_OnceFunctions
class a {
  let b: Int
  init(b: Int) {
    self.b = b
  }
}
struct c<m, d> {
  let p: m
  let g: d
  let q: Int
  let h: AnyObject
}
func i<n>(_: c<n, a>, _ e: (Int, String)) -> @once () -> Void {
  {
    e
  }
}
@inline(never)
func j(_ f: @once () -> Void) {
  f()
}
public func k() {
  let l = a(b: 2)
  let o = c(p: 3, g: l, q: 7, h: l)
  j(i(o, (1, "")))
}
