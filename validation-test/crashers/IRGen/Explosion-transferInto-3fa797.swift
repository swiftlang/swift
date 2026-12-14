// {"kind":"emit-irgen","original":"266a2700","signature":"swift::irgen::Explosion::transferInto(swift::irgen::Explosion&, unsigned int)","signatureAssert":"Assertion failed: (NextValue + n <= Values.size()), function claim","signatureNext":"RecordTypeInfo::reexplode"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
protocol a {
  associatedtype b
}
struct c: ~Copyable {
  deinit {
  }
}
func d<q: a>(
  e: q,
  t: Int,
  f: @escaping (Int, q) -> q.b
) -> () -> q.b {
  let s = f
  return {
    s(t, e)
  }
}
func g<h>(
  i: h
) -> () -> (String, Int) {
  {
    let r = ""
    return (r, MemoryLayout<h>.size)
  }
}
func j<h, k>(_ l: h, v: (inout Int, h) throws -> k) rethrows -> k {
  var u = 0
  return try v(&u, l)
}
func m<h>(i: h) -> Int {
  let n = c()
  let o = 0
  var p = 0
  j(i) { w, x in
    n
    o
  }
  return p
}
