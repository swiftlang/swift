// {"extraArgs":["-experimental-skip-non-inlinable-function-bodies"],"kind":"emit-sil","signature":"swift::SILPassManager::runTransformBody(swift::SILTransform*, llvm::function_ref<void ()>)","signatureNext":"SILPassManager::runModulePass"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -experimental-skip-non-inlinable-function-bodies %s
// REQUIRES: OS=macosx
import _Differentiation
public func d(_ y: Float) -> Float {
  y
}
@derivative(of: d)
public func e(_ y: Float) -> (value: Float, pullback: (Float) -> Float) {
  (
    y,
    {
      $0
    }
  )
}
