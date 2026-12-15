// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"emit-silgen","signature":"swift::TypeBase::getContextSubstitutions(swift::DeclContext const*, swift::GenericEnvironment*)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"TypeBase::getContextSubstitutionMap"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
extension a {
  actor b {
    let c = b
  }
}
