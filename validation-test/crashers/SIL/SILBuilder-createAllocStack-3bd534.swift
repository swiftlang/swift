// {"kind":"emit-sil","original":"9f281126","signature":"swift::SILBuilder::createAllocStack(swift::SILLocation, swift::SILType, std::__1::optional<swift::SILDebugVariable>, swift::HasDynamicLifetime_t, swift::IsLexical_t, swift::IsFromVarDecl_t, swift::UsesMoveableValueDebugInfo_t, bool)","signatureAssert":"Assertion failed: ((skipVarDeclAssert || Loc.isSynthesizedAST() || Var) && \"location is a VarDecl, but SILDebugVariable is empty\"), function createAllocStack","signatureNext":"GettablePropertyProjector::project"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
struct a<b> {
  var c: b
  var d = ""[keyPath: \.count]
}
func e<f>() -> f {
  var g = a(c: 0)
}
