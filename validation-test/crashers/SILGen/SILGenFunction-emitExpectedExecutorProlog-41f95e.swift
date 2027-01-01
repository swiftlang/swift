// {"extraArgs":["-enable-actor-data-race-checks"],"kind":"emit-silgen","original":"cbeeef34","signature":"swift::Lowering::SILGenFunction::emitExpectedExecutorProlog()","signatureAssert":"Assertion failed: (!type->hasTypeParameter()), function mapTypeIntoEnvironment","signatureNext":"Lowering::SILGenFunction::emitConstructorExpectedExecutorProlog"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-actor-data-race-checks %s
struct a {
}
actor b {
}
@globalActor struct f<c> {
  static var shared: b {
  }
}
@f<d> struct e<d> {
}
extension e where d == a {
  init() {
  }
}
