// {"extraArgs":["-emit-module-path","/dev/null"],"kind":"emit-sil","original":"4aee59e1","signature":"(anonymous namespace)::SILSerializer::writeSILBlock(swift::SILModule const*)","signatureAssert":"Assertion failed: (originalFnType->getNumResults() + numInoutParameters == dw.getResultIndices()->getCapacity() && \"Original function result count should match differentiability \" \"witness result indices capacity\"), function writeSILDifferentiabilityWitness","signatureNext":"Serializer::writeSIL"}
// RUN: not --crash %target-swift-frontend -emit-sil -emit-module-path /dev/null %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
public struct a {
}
public struct b {
  var c: Float
}
@differentiable()
public func d(
  h: b,
  e: inout a,
  f: Float
) -> (Float, Float) {
  let g = f
  return (g, h.c)
}
