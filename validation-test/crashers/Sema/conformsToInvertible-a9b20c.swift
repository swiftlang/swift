// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","signature":"conformsToInvertible(swift::CanType, swift::InvertibleProtocolKind)","signatureNext":"TypeBase::computeInvertibleConformances"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
extension a {
  b {
  discard c
  }
