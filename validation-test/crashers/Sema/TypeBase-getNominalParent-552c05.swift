// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","original":"605b4246","signature":"swift::TypeBase::getNominalParent()","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"collectAdditionalExtensionRequirements"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
protocol a {
  typealias b<c> = ()
  extension b {
  }
}
