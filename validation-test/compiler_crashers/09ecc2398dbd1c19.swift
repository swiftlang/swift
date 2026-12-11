// {"extraArgs":["-enable-experimental-feature","Lifetimes","-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","original":"ce506e93","signature":"$s9Optimizer13placeDestroys2of12atBoundaryOf7reusing_y3SIL5Value_p_AF16InstructionRangeVAF08SpecificK3SetVyAF0K0CGzAA19FunctionPassContextVtFTf4ennn_n","signatureAssert":"Assertion failed: (the terminator instruction must not have critical successors), function insert(after:location:_:insertFunc:)","signatureNext":"$s9Optimizer15PartitionedUsesV13fixupDestroysyyF"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-experimental-feature Lifetimes -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_NewMoveChecker
// REQUIRES: swift_swift_parser
struct a: ~Escapable {
}
enum b<c: ~Escapable, d: ~Escapable> {
  case e(c)
  case f(d)
}
extension b: Escapable where c: Escapable, d: Escapable {
}
@_lifetime(borrow g)
func h(_ g: a) -> a {
}
func i(k: b<a, a>) -> a {
  switch k {
  case .e(let j):
    return j
  case .f(let j):
    return h(j)
  }
}
