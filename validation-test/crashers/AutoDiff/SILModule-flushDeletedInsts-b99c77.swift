// {"extraArgs":["-O"],"kind":"emit-irgen","signature":"swift::SILModule::flushDeletedInsts()","signatureAssert":"Assertion failed: (result->use_empty() && \"deleted instruction is still used\"), function flushDeletedInsts","signatureNext":"SILPassManager::runTransformBody"}
// RUN: not --crash %target-swift-frontend -emit-irgen -O %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public typealias F = @differentiable(reverse) (Float) -> Float
@inline(never)
func a<T>(_ x: T) -> T? {
  x
}
public func b(_ f: @escaping F) -> F? {
  a(f)
}
