// {"extraArgs":["-enable-implicit-dynamic"],"kind":"emit-silgen","signature":"swift::SILBuilder::createFunctionRef(swift::SILLocation, swift::SILFunction*)","signatureAssert":"Assertion failed: (!F->isDynamicallyReplaceable()), function FunctionRefInst","signatureNext":"Lowering::SILGenModule::getOrCreateCustomDerivativeThunk"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-implicit-dynamic %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func d(_ y: Float) -> Float {
  y
}
@derivative(of: d)
func e(_ y: Float) -> (value: Float, pullback: (Float) -> Float) {
  (
    y,
    {
      $0
    }
  )
}
