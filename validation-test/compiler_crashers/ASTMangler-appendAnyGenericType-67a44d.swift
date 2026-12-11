// {"kind":"typecheck","original":"24cb730d","signature":"swift::Mangle::ASTMangler::appendAnyGenericType(swift::GenericTypeDecl const*, swift::Mangle::ASTMangler::BaseEntitySignature&)","signatureAssert":"Assertion failed: (AllowMarkerProtocols || !cast<ProtocolDecl>(decl)->isMarkerProtocol()), function appendAnyGenericType","signatureNext":"Mangle::ASTMangler::appendContext"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
import Distributed
@_marker protocol a {
  distributed actor b {
    typealias ActorSystem = LocalTestingDistributedActorSystem
    distributed func c() {
    }
  }
}
