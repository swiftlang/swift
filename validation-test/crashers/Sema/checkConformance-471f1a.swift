// {"kind":"typecheck","original":"5de26956","signature":"swift::checkConformance(swift::Type, swift::ProtocolDecl*, bool)","signatureAssert":"Assertion failed: (!type->hasTypeParameter() && \"must take a contextual type. if you really are ok with an \" \"indefinite answer (and usually YOU ARE NOT), then consider whether \" \"you really, definitely are ok with an indefinite answer, and \" \"use `checkConformanceWithoutContext` instead\"), function checkConformance","signatureNext":"TypeChecker::conformsToKnownProtocol"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a<b> {
  protocol c: a<Self> {
    associatedtype b
    func d() -> (a<b>) -> String
  }
  var e: c = e.d()(e)
}
