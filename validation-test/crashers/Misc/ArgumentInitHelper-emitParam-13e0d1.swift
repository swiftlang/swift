// {"frontendArgs":["-emit-silgen","-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"custom","signature":"(anonymous namespace)::ArgumentInitHelper::emitParam(swift::ParamDecl*)","signatureAssert":"Assertion failed: (argrv.getOwnershipKind() == OwnershipKind::Guaranteed), function updateArgumentValueForBinding","signatureNext":"Lowering::SILGenFunction::emitBasicProlog"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-library-evolution -experimental-lazy-typecheck %s
extension X {
  func f() {
  }
}
