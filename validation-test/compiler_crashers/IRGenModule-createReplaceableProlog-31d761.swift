// {"extraArgs":["-enable-experimental-feature","CoroutineAccessors","-enable-callee-allocated-coro-abi"],"kind":"emit-irgen","signature":"swift::irgen::IRGenModule::createReplaceableProlog(swift::irgen::IRGenFunction&, swift::SILFunction*)","signatureNext":"IRGenModule::emitSILFunction"}
// RUN: not --crash %target-swift-frontend -emit-irgen -enable-experimental-feature CoroutineAccessors -enable-callee-allocated-coro-abi %s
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
