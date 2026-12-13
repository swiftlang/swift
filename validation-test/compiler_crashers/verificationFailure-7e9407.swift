// {"extraArgs":["-O"],"kind":"emit-sil","original":"084aec5a","primaryIdx":1,"signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkApplyTypeDependentArguments","splits":[79]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-sil -O %t/main.swift -primary-file %t/x1.swift
//--- main.swift
protocol f {
}
extension f {
  func g<a>(_: (Self, a) -> a) -> (Self, a) -> a
}
//--- x1.swift
class a: f {
  func b<c>(
    e: c,
    d: (a, c) -> c
  ) -> Self {
    g(d)(self, e)
    return self
  }
}
