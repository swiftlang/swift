// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","original":"a15d02ea","signature":"swift::Decl::getDescriptiveKind() const","signatureNext":"formatDiagnosticArgument"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
protocol b {
  associatedtype c
}
extension a: b where c: <#type#> {
}
