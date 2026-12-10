// {"frontendArgs":["-emit-silgen","-experimental-lazy-typecheck","-enable-library-evolution"],"kind":"custom","signature":"emitTypeMemberGlobalVariable(swift::Lowering::SILGenModule&, swift::VarDecl*)","signatureAssert":"Assertion failed: (!var->getDeclContext()->isEffectivelyGenericContext() && \"generic static vars are not implemented yet\"), function emitTypeMemberGlobalVariable","signatureNext":"SILGenType::visitVarDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -experimental-lazy-typecheck -enable-library-evolution %s
struct S<T> {
  static var a: Int
}
