// {"extraArgs":["-enable-default-cmo","-sil-verify-all"],"kind":"emit-sil","original":"5c0c4112","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitAllocGlobalInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -enable-default-cmo -sil-verify-all %s
let a: String
