// {"kind":"typecheck","original":"f80b20ef","signature":"swift::getAssociatedTypeOfDistributedSystemOfActor(swift::DeclContext*, swift::Identifier)","signatureAssert":"Assertion failed: (type->isTypeParameter() && \"Expected a type parameter\"), function getConcreteType","signatureNext":"getDistributedActorSerializationType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import Distributed
struct a<b> {
  distributed actor c {
    typealias ActorSystem = d
    distributed func e()
    class d: DistributedActorSystem {
      typealias SerializationRequirement = Codable
    }
  }
}
