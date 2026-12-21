// {"extraArgs":["-language-mode","6"],"kind":"emit-sil","original":"e41f3c52","signature":"swift::regionanalysisimpl::PartitionOpTranslator::translateSILInstruction(swift::SILInstruction*)","signatureNext":"PartitionOpTranslator::translateSILBasicBlock"}
// RUN: not %target-swift-frontend -emit-sil -o /dev/null -language-mode 6 %s
struct a<b> {
  var c: () {
    init {
    }
    get {
    }
  }
  var d: b
  init() {
  }
}
