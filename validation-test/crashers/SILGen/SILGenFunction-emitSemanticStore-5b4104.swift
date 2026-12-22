// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitSemanticStore(swift::SILLocation, swift::SILValue, swift::SILValue, swift::Lowering::TypeLowering const&, swift::IsInitialization_t)","signatureAssert":"Assertion failed: (isa<To>(Val) && \"cast<Ty>() argument of incompatible type!\"), function cast","signatureNext":"Lowering::ManagedValue::assignInto"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a<b> {
  var d: b
  init() {
  }
}
class e: a<@Sendable (Int) -> String> {
  override var d: @Sendable (Int) -> String {
    get {
    }
    set {
    }
  }
}
enum f<g, l> {
}
func h<i>(_: inout i, j: (i) -> Void) {
}
func k<b, c>(t: f<b, c>) {
}
struct r<m> {
  var n: m
  func o<s, p>(
    s: (s) -> p
  ) {
  }
}
func q(v: e) {
  var u = r(n: v)
  h(&u.n.d) { w in }
}
