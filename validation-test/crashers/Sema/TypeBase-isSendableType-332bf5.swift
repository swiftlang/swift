// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","signature":"swift::TypeBase::isSendableType()","signatureNext":"AttributeChecker::visitNonisolatedAttr"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = ()
extension a {
  nonisolated var b = <#expression#>
}
