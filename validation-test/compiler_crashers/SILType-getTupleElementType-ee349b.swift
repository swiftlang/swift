// {"kind":"emit-silgen","signature":"swift::SILType::getTupleElementType(long) const","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::TupleElementAddressGenerator::projectElementAddress"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
func a<b>(_: b) -> b {
}
func c(d: @escaping @differentiable(  Float, Float)  -> Float)
  -> @differentiable(    Float, Float)  -> Float
{
  a(d)
}
