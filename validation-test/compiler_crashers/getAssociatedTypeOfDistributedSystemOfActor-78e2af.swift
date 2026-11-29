// {"kind":"typecheck","original":"e66dbb86","signature":"swift::getAssociatedTypeOfDistributedSystemOfActor(swift::DeclContext*, swift::Identifier)","signatureAssert":"Assertion failed: (type->isTypeParameter() && \"Expected a type parameter\"), function getConcreteType","signatureNext":"PatternBindingEntryRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import Distributed
struct a: Hashable {
  struct b<c> {
    distributed actor d {
      typealias ActorSystem = e
      class e: DistributedActorSystem {
        typealias ActorID = a
      }
    }
  }
}
