// {"extraArgs":["-enable-experimental-feature","ParserASTGen"],"kind":"emit-sil","original":"8c0673de","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitMarkUnresolvedReferenceBindingInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -enable-experimental-feature ParserASTGen %s
// REQUIRES: swift_feature_ParserASTGen
enum a {
  case b
}
struct c {
  var d: Int
  var e: a
  init(d: Int, e: a) {
    self.d = d
    self.e = e
  }
  var f: a {
    _read {
      yield e
    }
    _modify {
      yield &e
      inout g = e
    }
  }
}
