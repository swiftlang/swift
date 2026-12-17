// {"extraArgs":["-enable-experimental-feature","NewMoveChecker"],"kind":"emit-silgen","original":"5f015424","signature":"swift::SILBuilder::createExplicitCopyValue(swift::SILLocation, swift::SILValue)","signatureAssert":"Assertion failed: (!operand->getType().isTrivial(getFunction()) && \"Should not be passing trivial values to this api. Use instead \" \"emitCopyValueOperation\"), function createExplicitCopyValue","signatureNext":"Lowering::SILGenBuilder::createExplicitCopyValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-experimental-feature NewMoveChecker %s
// REQUIRES: swift_feature_NewMoveChecker
func a() {
  func b(c: consuming Int) {
    copy c
  }
}
