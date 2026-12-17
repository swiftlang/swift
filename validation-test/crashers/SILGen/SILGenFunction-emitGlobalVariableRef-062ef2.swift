// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitGlobalVariableRef(swift::SILLocation, swift::VarDecl*, std::__1::optional<swift::ActorIsolation>)","signatureAssert":"Assertion failed: (hasStorage() && \"not a stored global variable!\"), function isLazilyInitializedGlobal","signatureNext":"AccessEmitter::emitUsingStrategy"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
@attached(accessor) public macro M() = #externalMacro(module: "NoSuchModule", type: "NoSuch")
public enum a {
  @M @_silgen_name("x") public static var b: Int = b
}
