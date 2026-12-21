// {"extraArgs":["-enable-upcoming-feature","NonisolatedNonsendingByDefault"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitExpectedExecutorProlog()","signatureAssert":"Assertion failed: (F.isAsync()), function emitExpectedExecutorProlog","signatureNext":"Lowering::SILGenFunction::emitProlog"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-upcoming-feature NonisolatedNonsendingByDefault %s
// REQUIRES: swift_feature_NonisolatedNonsendingByDefault
struct a {
  static func b(c: Int) -> Int {
  }
  func d<e>(_: (e) async -> e, _: [e]) async {
    await d(a.b, [])
  }
}
