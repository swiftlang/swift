// {"kind":"emit-sil","signature":"swift::Lowering::AbstractionPattern::initSwiftType(swift::SubstitutionMap, swift::CanGenericSignature, swift::CanType, swift::Lowering::AbstractionPattern::Kind)","signatureAssert":"Assertion failed: (OrigType == signature.getReducedType(origType)), function initSwiftType","signatureNext":"LinearMapInfo::getBranchingTraceEnumLoweredType"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
struct a<b> {
  struct c {
    struct d<e> {
    }
  }
}
extension a<Int>.c.d {
  @differentiable()
  func f(h: Float) -> Float {
    let g = h
    return g > 0 ? g : 0
  }
}
