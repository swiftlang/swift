// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors","-enable-callee-allocated-coro-abi"],"kind":"emit-ir","signature":"swift::irgen::IRGenModule::createReplaceableProlog(swift::irgen::IRGenFunction&, swift::SILFunction*)","signatureNext":"IRGenModule::emitSILFunction"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -emit-ir -enable-experimental-feature CoroutineAccessors -enable-callee-allocated-coro-abi %s
// REQUIRES: swift_feature_CoroutineAccessors
struct a<b> {
  var c: b
  dynamic subscript() -> b {
    read {
      yield
      c
    }
  }
}
