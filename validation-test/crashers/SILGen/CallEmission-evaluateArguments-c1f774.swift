// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::CallEmission::evaluateArguments(swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::SILFunctionType>, llvm::ArrayRef<swift::LifetimeDependenceInfo>, swift::ForeignInfo const&)","signatureAssert":"Assertion failed: (isValid()), function isNecessary","signatureNext":"Lowering::CallEmission::applyNormalCall"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public class a {
  nonisolated(nonsending) public var b: String = ""
}
