// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-sil","signature":"$s3SIL14FieldIndexTrieV18withElementAddress7forLeaf4from__ySi_AA5Value_pAA7BuilderVyAC0F0OXEtF","signatureNext":"$s9Optimizer24LifetimeResolutionMarkerO18markUsesBeforeInit2of2in_ySaySiG_AA14ResolvableRootVxt3SIL15MutatingContextRzlFZAA012FunctionPassO0V_Tt2g5"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
// REQUIRES: swift_swift_parser
struct a<b>: ~Copyable {
  var c: b
  init() {
  }
  deinit {
  }
}
