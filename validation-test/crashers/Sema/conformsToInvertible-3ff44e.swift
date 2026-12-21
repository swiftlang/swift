// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","signature":"conformsToInvertible(swift::CanType, swift::InvertibleProtocolKind)","signatureNext":"TypeBase::computeInvertibleConformances"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
extension a {
  func b() {
  discard c
  }
