// {"kind":"emit-sil","signature":"(anonymous namespace)::DifferentiationTransformer::processDifferentiableFunctionInst(swift::DifferentiableFunctionInst*)","signatureAssert":"Assertion failed: (silFnIt != afdToSILFn.end() && \"Expect present curry thunk to SIL function mapping after \" \"'afdToSILFn' cache fill\"), function getUnwrappedCurryThunkFunction","signatureNext":"Differentiation::run"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public protocol a {
  associatedtype b: Differentiable
  func c(d: b, d: b) -> b
}
@inlinable
func e<f: a>(
  h: f
) {
  let g: @differentiable(    f.b, f.b)  -> f.b = h.c
}
