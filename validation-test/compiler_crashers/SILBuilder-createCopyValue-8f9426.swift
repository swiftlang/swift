// {"extraArgs":["-O","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","signature":"swift::SILBuilder::createCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: ((getFunction().getFunctionStage() == SILStage::Raw || !operand->getType().isMoveOnly()) && \"should not be copying move-only values in canonical SIL\"), function createCopyValue","signatureNext":"BridgedBuilder::createCopyValue"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -enable-experimental-feature Lifetimes %s
// REQUIRES: swift_feature_Lifetimes
enum c: Error {
  case d(Int)
}
public struct e<f>: ~Escapable {
  var g: UnsafePointer<f>
  var q: Int
  @_unsafeNonescapableResult
  init(g: UnsafePointer<f>, q: Int) {
    self.g = g
    self.q = q
  }
}
struct h<f>: ~Escapable, ~Copyable {
  var i: e<f>
  var r = 0
  @_lifetime(copy i)
  init(i: e<f>) {
    self.i = i
  }
  func s(_ j: inout Int) throws(c) {
    if j < 0 {
      throw .d(j)
    }
  }
}
@inline(never)
func k(_ t: consuming h<Int>) -> Int {
  t.r
}
struct l {
  var u: Int
  var m: Int
  init(u: Int, m: Int) {
    self.u = u
    self.m = m
  }
  mutating func n(_ i: e<Int>) throws -> Int {
    var t = h(i: i)
    try t.s(&u)
    return k(t)
  }
}
public func o(i: e<Int>, a: Int, b: Int) throws -> Int {
  var p = l(u: a, m: b)
  return try p.n(i)
}
