// {"frontendArgs":["-emit-silgen","-experimental-lazy-typecheck","-enable-library-evolution"],"kind":"custom","signature":"swift::Lowering::SILGenModule::emitGlobalInitialization(swift::PatternBindingDecl*, unsigned int)","signatureAssert":"Assertion failed: (!pd->getDeclContext()->isEffectivelyGenericContext()), function emitGlobalInitialization","signatureNext":"SILGenType::emitType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -experimental-lazy-typecheck -enable-library-evolution %s
struct G<T> {
  static var t = 0
}
