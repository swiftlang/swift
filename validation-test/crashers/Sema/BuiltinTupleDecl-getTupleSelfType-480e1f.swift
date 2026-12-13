// {"extraArgs":["-enable-experimental-feature","TupleConformances"],"kind":"typecheck","original":"6d7c5241","signature":"swift::BuiltinTupleDecl::getTupleSelfType(swift::ExtensionDecl const*) const","signatureAssert":"Assertion failed: (genericParams->getParams().size() == 1), function getTupleSelfType","signatureNext":"DeclContext::getSelfInterfaceType"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature TupleConformances %s
// REQUIRES: swift_feature_TupleConformances
typealias a<b, c> = ()
extension a {
}
