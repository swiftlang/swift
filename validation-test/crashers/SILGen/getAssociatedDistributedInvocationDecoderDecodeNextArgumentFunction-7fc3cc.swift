// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::getAssociatedDistributedInvocationDecoderDecodeNextArgumentFunction(swift::ValueDecl*)","signatureAssert":"Assertion failed: ((systemNominal || systemTy->isTypeParameter()) && \"actor system must be a nominal type or a type parameter\"), function getAssociatedDistributedInvocationDecoderDecodeNextArgumentFunction","signatureNext":"SILFunctionBuilder::addFunctionAttributes"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
// REQUIRES: OS=macosx
import Distributed
@inlinable public func f(x: a) async throws {
  try await x.b()
}
public distributed actor a {
  public distributed func b() {
  }
}
