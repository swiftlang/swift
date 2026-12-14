// {"extraArgs":["-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","original":"eb657f94","signature":"$s5Basic12precondition__4file4line8functionySb_SSyXKs12StaticStringVSuAGtFySPys4Int8VGXEfU_","signatureAssert":"Assertion failed: (mutualy exclusive lifetime specifiers), function subscript(_:)","signatureNext":"$sSS11withCStringyxxSPys4Int8VGq_YKXEq_YKs5ErrorR_r0_lFyt_s5NeverOTgq5080$s5Basic12precondition__4file4line8functionySb_SSyXKs12StaticStringVSuAGtFySPys4C7VGXEfU_s0lM0VAJSuTf1ncn_n"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_swift_parser
public
  struct a: ~Copyable, ~Escapable
{
  public
    var b: a
  {
    @_lifetime(borrow self) get {
    }
  }
}
