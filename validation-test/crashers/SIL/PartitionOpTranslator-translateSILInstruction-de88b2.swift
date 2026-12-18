// {"extraArgs":["-swift-version","6","-enable-experimental-feature","BuiltinModule","-enable-experimental-feature","Lifetimes"],"kind":"emit-sil","signature":"swift::regionanalysisimpl::PartitionOpTranslator::translateSILInstruction(swift::SILInstruction*)::'lambda0'()::operator()() const","signatureAssert":"Assertion failed: ((TranslationSemantics::LookThrough != TranslationSemantics::LookThrough || isStaticallyLookThroughInst(inst)) && \"Out of sync?!\"), function visitDereferenceBorrowAddrInst","signatureNext":"PartitionOpTranslator::translateSILBasicBlock"}
// RUN: not --crash %target-swift-frontend -emit-sil -swift-version 6 -enable-experimental-feature BuiltinModule -enable-experimental-feature Lifetimes %s
// REQUIRES: OS=macosx
// REQUIRES: swift_feature_BuiltinModule
// REQUIRES: swift_feature_Lifetimes
import Builtin
struct a<b>: ~Escapable {
  let c: Builtin.Borrow<b>
  var d: b {
    borrow {
      Builtin.dereferenceBorrow(c)
    }
  }
}
