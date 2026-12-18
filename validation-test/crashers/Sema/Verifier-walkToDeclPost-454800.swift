// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","signature":"(anonymous namespace)::Verifier::walkToDeclPost(swift::Decl*)","signatureNext":"Traversal::doIt"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a<each b> = (repeat each b)
protocol c {
}
extension a: c where repeat each b: c {
  init() {
  }
}
