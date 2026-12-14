// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"emit-irgen","signature":"(anonymous namespace)::DeclChecker::visitExtensionDecl(swift::ExtensionDecl*)","signatureAssert":"Assertion failed: (false && \"Huh?\"), function isValidExtendedTypeForTupleExtension","signatureNext":"DeclChecker::visit"}
// RUN: not --crash %target-swift-frontend -emit-irgen -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a = (repeat b)
extension a {
}
