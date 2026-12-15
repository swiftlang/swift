// {"frontendArgs":["-emit-silgen","-disable-objc-attr-requires-foundation-module"],"kind":"custom","signature":"(anonymous namespace)::DestructureInputs::maybeAddForeignErrorParameter()","signatureAssert":"Assertion failed: (Ptr && \"Cannot dereference a null Type!\"), function operator->","signatureNext":"DestructureInputs::destructure"}
// RUN: not --crash %target-swift-frontend -emit-silgen -disable-objc-attr-requires-foundation-module %s
// REQUIRES: objc_interop
class B {
  @objc func f() throws {
  }
}
