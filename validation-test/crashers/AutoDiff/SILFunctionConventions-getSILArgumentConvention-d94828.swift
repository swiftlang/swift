// {"kind":"emit-silgen","signature":"swift::SILFunctionConventions::getSILArgumentConvention(unsigned int) const","signatureAssert":"Assertion failed: (index < getNumSILArguments()), function getSILArgumentConvention","signatureNext":"ImmutableAddressUseVerifier::isConsumingOrMutatingApplyUse"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public class a: Differentiable {
}
public func b<c>(e: c) -> c {
}
@derivative(of: b)
public func d<c: a>(e: c) -> (
  value: c,
  pullback: (c.TangentVector) -> c.TangentVector
) {
}
