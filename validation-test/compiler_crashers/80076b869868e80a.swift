// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","original":"48d08eb6","signature":"$s5Basic12precondition__4file4line8functionySb_SSyXKs12StaticStringVSuAGtFySPys4Int8VGXEfU_","signatureAssert":"Assertion failed: (), function  at","signatureNext":"$sSS11withCStringyxxSPys4Int8VGq_YKXEq_YKs5ErrorR_r0_lFyt_s5NeverOTgq5080$s5Basic12precondition__4file4line8functionySb_SSyXKs12StaticStringVSuAGtFySPys4C7VGXEfU_s0lM0VAJSuTf1ncn_n"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature CoroutineAccessors -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_CoroutineAccessors
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_swift_parser
class a {
}
protocol b {
}
protocol c: b {
}
struct j: c {
  let m: a
}
class d {
  init(_: a) {
  }
  subscript(e f: b) -> MutableSpan<UInt8> {
    yielding borrow {
    }
    yielding mutate {
    }
  }
}
func g(_: inout MutableSpan<UInt8>, h: UInt8) {
  func i(k: a) {
    let n = d(k)
    let l = j(m: k)
    g(&n[e: l], h: 2)
  }
}
