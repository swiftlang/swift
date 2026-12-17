// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getSubstitutionMapWithCapturedEnvironments(swift::SILDeclRef, swift::CaptureInfo const&, swift::SubstitutionMap)","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null GenericSignature!\"), function operator->","signatureNext":"SILGenApply::visitDeclRefExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
// REQUIRES: OS=macosx
@backDeployed(before: macOS 52.1) public func b() {
  d()
}
public func d<c>() {
}
