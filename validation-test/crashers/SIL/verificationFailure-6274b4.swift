// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreBorrowInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-sil-opaque-values %s
struct a<b> {
  var c: b
  var d: b {
    borrow {
      c
    }
  }
}
struct e {
  var f: a<String>
  var g: String {
    borrow {
      f.d
    }
  }
}
