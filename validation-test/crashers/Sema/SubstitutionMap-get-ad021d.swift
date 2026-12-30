// {"kind":"typecheck","original":"2119f836","signature":"swift::SubstitutionMap::get(swift::GenericSignature, swift::InFlightSubstitution&)","signatureAssert":"Assertion failed: ((replacement->hasError() || gp->isParameterPack() == replacement->is<PackType>()) && \"replacement for pack parameter must be a pack type\"), function get","signatureNext":"TypeBase::getContextSubstitutionMap"}
// RUN: not --crash %target-swift-frontend -typecheck %s
struct a < each b {
  func c<each d> -> (repeat ((each b)? each d)) {
    func e<b>(_: b)
    e(a< >.c()
