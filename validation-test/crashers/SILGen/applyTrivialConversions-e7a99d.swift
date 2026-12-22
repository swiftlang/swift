// {"kind":"emit-silgen","signature":"applyTrivialConversions(swift::Lowering::SILGenFunction&, swift::SILLocation, swift::Lowering::ManagedValue, swift::SILType)","signatureNext":"ResultPlanner::execute"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
struct b<c, n> {
  var d: c
}
protocol e {
}
extension Int: e {
}
protocol f {
  associatedtype g
  func foo() -> g
}
struct h: f {
  func foo() -> some e {
    5
  }
}
protocol i {
  associatedtype j
  var k: b<j, a> {
    borrow
  }
}
protocol l: i {
}
struct m: l {
  var k: b<h.g, a>
}
