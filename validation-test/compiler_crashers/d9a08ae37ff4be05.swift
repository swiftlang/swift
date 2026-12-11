// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"a6381b0c","signature":"$s5Basic12precondition__4file4line8functionySb_SSyXKs12StaticStringVSuAGtFySPys4Int8VGXEfU_","signatureAssert":"Assertion failed: (expected a closure argument), function closureArgumentInvocation(_:)","signatureNext":"$sSS11withCStringyxxSPys4Int8VGq_YKXEq_YKs5ErrorR_r0_lFyt_s5NeverOTgq5080$s5Basic12precondition__4file4line8functionySb_SSyXKs12StaticStringVSuAGtFySPys4C7VGXEfU_s0lM0VAJSuTf1ncn_n"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
// REQUIRES: swift_swift_parser
enum a: Error {
  case b
}
protocol d {
}
struct e: d {
  init(f: AnyObject) {
  }
}
class g {
}
func h<i>(_: i) {
}
func j(_: inout d, l: () throws -> Int) {
}
func k(c: g) {
  var m: d = e(f: c)
  h {
    j(&m) {
      throw a.b
    }
  }
}
