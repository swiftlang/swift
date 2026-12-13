// {"frontendArgs":["-emit-irgen","-primary-file"],"kind":"custom","signature":"swift::irgen::ProtocolInfo::getFunctionIndex(swift::SILDeclRef) const","signatureNext":"emitWitnessMethodValue","splits":[144]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-irgen -primary-file %t/main.swift %t/x1.swift
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
//--- main.swift
import _Differentiation
protocol P {
  func f(_ x: Float) -> Float
}
@differentiable(reverse)
func g<T: P>(p: T, x: Float) -> Float {
  p.f(x)
}
//--- x1.swift
import _Differentiation
extension P {
  @derivative(of: f)
  func df(_ x: Float) -> (value: Float, pullback: (Float) -> Float) { fatalError() }
}
