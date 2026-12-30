// {"extraArgs":["-O"],"kind":"emit-irgen","original":"c0d5a1f5","signature":"(anonymous namespace)::IRGenSILFunction::visitDebugValueInst(swift::DebugValueInst*)","signatureAssert":"Assertion failed: (BB == Builder.GetInsertBlock() && InsertPt == Builder.GetInsertPoint() && \"DebugBB content must not affect control flow!\"), function visitDebugValueInst","signatureNext":"IRGenSILFunction::emitSILFunction"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O %s
protocol a {
}
struct b<c, d> {
}
func e<each f, each k>(
  g: repeat b<each f, each k>
) -> [a] {
  func n<each h>(i: repeat each h) -> [a] {
    var j: [a] = []
    return j
  }
  return n()
}
public func l<each f>() -> some Any {
  let m = e()
  let o = (repeat (each f).self)
  return (m, o)
}
