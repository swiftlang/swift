// {"kind":"typecheck","signature":"swift::RootProtocolConformance::getWitnessDeclRef(swift::ValueDecl*) const","signatureAssert":"Assertion failed: (!witnessDC->isInnermostContextGeneric()), function getWitnessDeclRef","signatureNext":"ConformanceHasEffectRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@rethrows protocol a {
  func b
  rethrows  enum d: a {
    case e(Int)
    func b<c> -> c {
      func f<g: a>(_: g ) rethrows
      f(d.e(0
