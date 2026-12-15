// {"extraArgs":["-enable-experimental-feature","CxxImplementation"],"kind":"typecheck","signature":"swift::AbstractFunctionDecl::setForeignAsyncConvention(swift::ForeignAsyncConvention const&)","signatureAssert":"Assertion failed: (!conventionsMap.count(this) && \"error convention already set\"), function setForeignAsyncConvention","signatureNext":"IsObjCRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -typecheck -enable-experimental-feature CxxImplementation %s
// REQUIRES: objc_interop
// REQUIRES: swift_feature_CxxImplementation
class C {
  @objc @cxx func f() async {
  }
}
