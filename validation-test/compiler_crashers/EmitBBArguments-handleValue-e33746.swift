// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-silgen","original":"38dcb9ab","signature":"(anonymous namespace)::EmitBBArguments::handleValue(swift::Lowering::AbstractionPattern, swift::CanType, swift::Lowering::Initialization*)","signatureAssert":"Assertion failed: (v->getType().isObject()), function operator()","signatureNext":"ArgumentInitHelper::makeArgument"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  init(c: (Int, (repeat each b))) {
  }
}
