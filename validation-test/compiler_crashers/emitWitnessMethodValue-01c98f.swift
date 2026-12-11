// {"frontendArgs":["-emit-ir","-primary-file"],"kind":"custom","signature":"swift::irgen::emitWitnessMethodValue(swift::irgen::IRGenFunction&, llvm::Value*, swift::SILDeclRef)","signatureNext":"IRGenSILFunction::visitWitnessMethodInst","splits":[144]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-ir -primary-file %t/a.swift %t/b.swift
// REQUIRES: differentiable_programming
//--- a.swift
import _Differentiation
protocol P {
  func f(_ x: Float) -> Float
}
@differentiable(reverse)
func g<T: P>(p: T, x: Float) -> Float {
  p.f(x)
}
//--- b.swift
import _Differentiation
extension P {
  @derivative(of: f)
  func df(_ x: Float) -> (value: Float, pullback: (Float) -> Float) { fatalError() }
}
