// {"extraArgs":["-enable-implicit-dynamic"],"kind":"emit-sil","original":"0e63194d","signature":"swift::SILBuilder::createFunctionRef(swift::SILLocation, swift::SILFunction*)","signatureAssert":"Assertion failed: (!F->isDynamicallyReplaceable()), function FunctionRefInst","signatureNext":"VJPCloner::Implementation::visitReturnInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-implicit-dynamic %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a: Differentiable {
  @differentiable()
  mutating func b() {
  }
}
