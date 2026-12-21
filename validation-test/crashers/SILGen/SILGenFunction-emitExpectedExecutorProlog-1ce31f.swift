// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitExpectedExecutorProlog()","signatureAssert":"Assertion failed: (!type->hasTypeParameter()), function mapTypeIntoEnvironment","signatureNext":"Lowering::SILGenFunction::emitProlog"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
actor a {
}
@globalActor
struct b<c> {
  static var shared: a {
  }
  @b
  func d() {
    typealias e = () async -> Int
    let f: e = {
      let ()
    }
  }
}
