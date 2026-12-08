// {"kind":"emit-silgen","signature":"(anonymous namespace)::ResultPlanner::planIntoDirect(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::AbstractionPattern, swift::CanType, swift::SILResultInfo)","signatureAssert":"Assertion failed: (!array.empty() && \"claiming next from empty array!\"), function claimNext","signatureNext":"ResultPlanner::planExpandedIntoDirect"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
}
enum c {
}
class d<b, e> {
  var g: b {
    borrow {
    }
  }
}
class f: d<(Int, a<Int>), c> {
  override var g: (Int, a<Int>) {
    borrow {
    }
  }
}
