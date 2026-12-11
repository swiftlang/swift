// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-ir","original":"427f2e9c","signature":"swift::irgen::emitBuiltinCall(swift::irgen::IRGenFunction&, swift::BuiltinInfo const&, swift::BuiltinInst*, llvm::ArrayRef<swift::SILType>, swift::irgen::Explosion&, swift::irgen::Explosion&)","signatureNext":"IRGenSILFunction::visitBuiltinInst"}
// RUN: not --crash %target-swift-frontend -emit-ir -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
class a {
  func e<b>(
    _: b,
    isolation: Actor? = #isolation
  ) {
  }
}
actor c {
  let f: a
  var g: [Int]
  init() async {
    var d = [Int]()
    g = d
    f = a()
    f.e(g)
  }
}
