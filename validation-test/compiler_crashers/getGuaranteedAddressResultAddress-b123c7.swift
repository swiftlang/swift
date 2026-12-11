// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"getGuaranteedAddressResultAddress(swift::SILValue, (anonymous namespace)::AddressLoweringState&)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ReturnRewriter::rewriteReturn"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
struct a {
  var b: String
}
struct c {
  var d: a
  var e: a {
    borrow {
      d
    }
  }
}
