// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","original":"9bb11250","signature":"getGuaranteedAddressResultAddress(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ReturnRewriter::rewriteReturnBorrow"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
class a {
}
struct b {
  var c: a
}
protocol d {
  associatedtype e
  var f: e {
    borrow
  }
}
protocol g: d {
}
protocol h: g {
}
struct i: h {
  var f: b
}
