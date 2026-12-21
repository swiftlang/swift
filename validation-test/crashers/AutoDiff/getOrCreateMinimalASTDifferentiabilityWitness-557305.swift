// {"frontendArgs":["-emit-sil","-primary-file"],"kind":"custom","signature":"swift::autodiff::getOrCreateMinimalASTDifferentiabilityWitness(swift::SILModule&, swift::SILFunction*, swift::DifferentiabilityKind, swift::IndexSubset*, swift::IndexSubset*)","signatureAssert":"Assertion failed: (original->isExternalDeclaration() && \"SILGen should create differentiability witnesses for all function \" \"definitions with explicit differentiable attributes\"), function getOrCreateMinimalASTDifferentiabilityWitness","signatureNext":"DifferentiationTransformer::processDifferentiableFunctionInst","splits":[117]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-sil -primary-file %t/a.swift %t/b.swift
// REQUIRES: differentiable_programming
//--- a.swift
import _Differentiation
func f(_ x: Float) -> Float { x }
func g() -> @differentiable(reverse) (Float) -> Float { f }
//--- b.swift
import _Differentiation
@derivative(of: f)
func df(_ x: Float) -> (value: Float, pullback: (Float) -> Float) {
  fatalError()
}
