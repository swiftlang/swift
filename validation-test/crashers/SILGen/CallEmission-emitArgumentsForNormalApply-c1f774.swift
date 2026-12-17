// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"(anonymous namespace)::CallEmission::emitArgumentsForNormalApply(swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::SILFunctionType>, llvm::ArrayRef<swift::LifetimeDependenceInfo>, swift::ForeignInfo const&, llvm::SmallVectorImpl<swift::Lowering::ManagedValue>&, std::__1::optional<swift::SILLocation>&)","signatureAssert":"Assertion failed: (isValid()), function isNecessary","signatureNext":"CallEmission::apply"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public class a {
  nonisolated(nonsending) public var b: String = ""
}
