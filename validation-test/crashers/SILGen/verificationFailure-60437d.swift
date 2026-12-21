// {"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitStoreBorrowInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
struct b<c> {
  var d: c
  var e: c {
    borrow {
    }
  }
}
struct f {
  var g: b<a>
  subscript() -> a {
    borrow {
      g.e
    }
  }
}
