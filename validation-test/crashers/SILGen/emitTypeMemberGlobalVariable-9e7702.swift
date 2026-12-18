// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"emitTypeMemberGlobalVariable(swift::Lowering::SILGenModule&, swift::VarDecl*)","signatureAssert":"Assertion failed: (!var->getDeclContext()->isEffectivelyGenericContext() && \"generic static vars are not implemented yet\"), function emitTypeMemberGlobalVariable","signatureNext":"SILGenExtension::visitVarDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
public class a<b> {
}
extension a {
  public static var c
}
