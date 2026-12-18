// {"kind":"typecheck","signature":"swift::RootProtocolConformance::getWitnessDeclRef(swift::ValueDecl*) const","signatureAssert":"Assertion failed: (!witnessDC->isInnermostContextGeneric()), function getWitnessDeclRef","signatureNext":"ConformanceHasEffectRequest::evaluate"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
@rethrows protocol a {
  b
  rethrows  enum d: a {
    case e(Int)
    func b<c> -> c {
      func f<g: a>(g ) rethrows
      f(d.e(0
