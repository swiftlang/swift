// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"getCallDestructure(swift::FullApplySite)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"ApplyRewriter::convertApplyWithIndirectResults"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-sil-opaque-values %s
enum a {
  func b<c, d>(e: c, f: () throws(d) -> Void) {
    withoutActuallyEscaping(f) { g in
    }
  }
}
