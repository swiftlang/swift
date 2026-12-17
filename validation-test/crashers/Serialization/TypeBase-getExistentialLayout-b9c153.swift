// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"f59eddf5","signature":"swift::TypeBase::getExistentialLayout()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"deriveBodyDistributed_invokeHandlerOnReturn"}
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
// REQUIRES: OS=macosx
import Distributed
struct a: DistributedActorSystem {
  typealias ResultHandler = b
  class b: DistributedTargetInvocationResultHandler {
    typealias SerializationRequirement = Codable
    func onReturn<c: Codable>(value: c) async throws
  }
}
