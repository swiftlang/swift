// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenModule::emitGlobalInitialization(swift::PatternBindingDecl*, unsigned int)","signatureAssert":"Assertion failed: (!pd->getDeclContext()->isEffectivelyGenericContext()), function emitGlobalInitialization","signatureNext":"SILGenExtension::visitPatternBindingDecl"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
extension Equatable {
  @_silgen_name("x") public static var a = 0
}
