// {"kind":"emit-silgen","signature":"(anonymous namespace)::ExpanderBase<(anonymous namespace)::ResultPlanner, (anonymous namespace)::IndirectSlot>::expand(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType)","signatureAssert":"Assertion failed: (!array.empty() && \"claiming next from empty array!\"), function claimNext","signatureNext":"ResultPlanner::plan"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func b<c>(_: inout (Int) -> c, d: (Int) -> c) {
}
class e<f, k> {
  var g: (f) -> k
  init() {
  }
  func h(_: f) -> k {
  }
  func i() {
  }
}
class l<k>: e<Int, k> {
}
class m<c>: l<(c, Int)> {
  override var g: (Int) -> (c, Int) {
    willSet {
    }
  }
}
class j: m<String> {
  override func h(_: Int) -> (String, Int) {
    b(
      &g,
      d: {
        ("", $0)
      })
    let a = i
  }
}
