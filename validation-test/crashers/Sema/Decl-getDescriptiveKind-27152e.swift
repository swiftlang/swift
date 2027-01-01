// {"extraArgs":["-language-mode","6","-enable-experimental-feature","TupleConformances"],"kind":"typecheck","original":"b20bf7c7","signature":"swift::Decl::getDescriptiveKind() const","signatureNext":"PrettyPrintDeclRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck -language-mode 6 -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = () ;
extension a {
  @Sendable func <#declaration#>()
}
