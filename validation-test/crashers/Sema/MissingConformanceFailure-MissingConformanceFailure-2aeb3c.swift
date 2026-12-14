// {"kind":"typecheck","original":"1f910c5a","signature":"swift::constraints::MissingConformanceFailure::MissingConformanceFailure(swift::constraints::Solution const&, swift::constraints::ConstraintLocator*, std::__1::pair<swift::Type, swift::Type>)","signatureAssert":"Assertion failed: (getGenericContext() && \"Affected decl not within a generic context?\"), function RequirementFailure","signatureNext":"MissingConformance::diagnose"}
// RUN: not --crash %target-swift-frontend -typecheck %s
// REQUIRES: OS=macosx
[].reduce?(Int) {
  a in
  a {
  }
  []
}
