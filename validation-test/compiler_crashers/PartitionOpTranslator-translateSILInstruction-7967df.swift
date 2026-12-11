// {"extraArgs":["-swift-version","6","-enable-experimental-feature","BuiltinModule","-enable-experimental-feature","AddressableTypes"],"kind":"emit-sil","signature":"swift::regionanalysisimpl::PartitionOpTranslator::translateSILInstruction(swift::SILInstruction*)::'lambda0'()::operator()() const","signatureAssert":"Assertion failed: ((TranslationSemantics::LookThrough != TranslationSemantics::LookThrough || isStaticallyLookThroughInst(inst)) && \"Out of sync?!\"), function visitMakeAddrBorrowInst","signatureNext":"PartitionOpTranslator::translateSILBasicBlock"}
// RUN: not --crash %target-swift-frontend -emit-sil -swift-version 6 -enable-experimental-feature BuiltinModule -enable-experimental-feature AddressableTypes %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_AddressableTypes
// REQUIRES: swift_feature_BuiltinModule
import Builtin
@_addressableForDependencies
struct a {
  init(b: a) {
    Builtin.makeBorrow(b)
  }
}
