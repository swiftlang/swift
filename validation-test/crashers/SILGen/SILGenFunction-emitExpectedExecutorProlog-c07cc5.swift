// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitExpectedExecutorProlog()","signatureAssert":"Assertion failed: (F.isAsync() || F.isDefer()), function emitExpectedExecutorProlog","signatureNext":"Lowering::SILGenFunction::emitProlog"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@frozen public struct a {
  nonisolated(nonsending) public var b: String
}
