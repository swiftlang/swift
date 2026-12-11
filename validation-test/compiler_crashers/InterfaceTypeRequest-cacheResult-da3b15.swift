// {"kind":"typecheck","original":"8ad0c80e","signature":"swift::InterfaceTypeRequest::cacheResult(swift::Type) const","signatureAssert":"Assertion failed: (!type->hasPrimaryArchetype() && \"Archetype in interface type\"), function cacheResult","signatureNext":"ParamDecl::createImplicit"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import Distributed
struct a<b> {
  class c: DistributedActorSystem {
    typealias ResultHandler = d
    struct d: DistributedTargetInvocationResultHandler {
      typealias SerializationRequirement = Codable
      func onReturn<e: Codable>(value: e) async throws
    }
  }
}
