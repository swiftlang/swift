// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitManagedBufferWithCleanup(swift::SILValue, swift::Lowering::TypeLowering const&)","signatureAssert":"Assertion failed: (lowering.getLoweredType().getAddressType() == v->getType() || !silConv.useLoweredAddresses()), function emitManagedBufferWithCleanup","signatureNext":"ResultPlanner::execute"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
protocol b {
  associatedtype c: Differentiable
  @differentiable(reverse)
  func d(_: Float) -> c
}
struct h: b {
  func d(_ g: Float) -> some Differentiable {
    g
  }
}
