// {"kind":"emit-sil","signature":"swift::SILBuilder::createAllocStack(swift::SILLocation, swift::SILType, std::__1::optional<swift::SILDebugVariable>, swift::HasDynamicLifetime_t, swift::IsLexical_t, swift::IsFromVarDecl_t, swift::UsesMoveableValueDebugInfo_t, bool)","signatureAssert":"Assertion failed: ((skipVarDeclAssert || Loc.isSynthesizedAST() || Var) && \"location is a VarDecl, but SILDebugVariable is empty\"), function createAllocStack","signatureNext":"PullbackCloner::Implementation::createFunctionLocalAllocation"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
// REQUIRES: OS=macosx
// REQUIRES: differentiable_programming
import _Differentiation
@propertyWrapper
struct a<b> {
  var wrappedValue: b
}
extension a: Differentiable {
}
struct c<d: Differentiable>: Differentiable {
  @a var e: d
  var h: d
}
@differentiable()
func f(i: Float) -> Float {
  var g = c(e: i, h: i)
  return g.h
}
