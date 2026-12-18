// {"kind":"typecheck","original":"6b9b186a","signature":"swift::SubstitutionMap::get(swift::GenericSignature, swift::InFlightSubstitution&)","signatureAssert":"Assertion failed: ((replacement->hasError() || gp->isParameterPack() == replacement->is<PackType>()) && \"replacement for pack parameter must be a pack type\"), function get","signatureNext":"ExistentialTypeGeneralization::get"}
// RUN: not %target-swift-frontend -typecheck %s
@available(SwiftStdlib 6.0, *)
class a<each b> {
  class c {
    func d() -> c & Sendable
  }
}
