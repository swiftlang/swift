// {"kind":"emit-irgen","signature":"(anonymous namespace)::PayloadEnumImplStrategyBase::reexplode(swift::irgen::Explosion&, swift::irgen::Explosion&) const","signatureAssert":"Assertion failed: (NextValue + n <= Values.size()), function claim","signatureNext":"RecordTypeInfo::reexplode"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
class a {
  var b: Int
  init(b: Int) {
    self.b = b
  }
}
struct c: ~Copyable {
  deinit {
  }
}
struct d: ~Copyable {
  var s: UnsafeRawPointer?
}
func e<f>(t: () -> f) {
}
func j<g, h>(
  u: h,
  v: borrowing c,
  m: borrowing d
) -> Int where h == g {
  var i = 0
  e {
    v
    m
  }
  return i
}
