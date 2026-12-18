// {"extraArgs":["-enable-sil-opaque-values","-enable-testing"],"kind":"emit-silgen","original":"8cca77ae","signature":"swift::SILType::getTupleElementType(long) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ResultPlanner::planExpandedFromDirect"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-sil-opaque-values -enable-testing %s
// REQUIRES: OS=macosx
import _Differentiation
struct a {
  var b: @differentiable(    Float, Float)  -> Float
}
