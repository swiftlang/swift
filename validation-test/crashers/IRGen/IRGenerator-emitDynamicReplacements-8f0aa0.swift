// {"kind":"emit-irgen","original":"e679ed3a","signature":"swift::irgen::IRGenerator::emitDynamicReplacements()","signatureAssert":"Assertion failed: (origFuncTypes.size() == newFuncTypes.size()), function emitDynamicReplacements","signatureNext":"IRGenRequest::evaluate"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
protocol a {
  func d() -> Int
}
struct e: a {
  var f: Int
  func d() -> Int {
    f
  }
}
struct h: a {
  var f: Int
  func d() -> Int {
    2
  }
}
struct g {
  dynamic var k: some a {
    e(f: 7)
  }
}
extension g {
  @_dynamicReplacement(for:k)
  var i: some a {
    h(f: 3)
  }
}
protocol j {
}
protocol s {
  func l<m>(_: m, n: (m) -> m) -> m
}
func o(
  _ x: Int,
  _: (Int) -> Int,
  p: j
) -> Int {
  let y = x
  return y
}
func q(
  _ r: Int,
  _ n: (Int) -> Int,
  u: s
) -> Int {
  let z = r
  return u.l(z, n: n)
}
func v(
  f: Int,
  p: j,
  u: s
) -> Int {
  let b = g().k.d()
  let c = o(
    b,
    { w in
      f
    }, p: p)
  return q(
    c,
    { w in
      1
    }, u: u)
}
extension g {
  @_dynamicReplacement(for:k)
  var t: some a {
    h(f: 7)
  }
}
