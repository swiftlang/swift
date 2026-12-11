// {"extraArgs":["-language-mode","6","-default-isolation","MainActor"],"kind":"emit-sil","original":"fa727c1b","signature":"formatDiagnosticArgument(llvm::StringRef, llvm::StringRef, llvm::ArrayRef<swift::DiagnosticArgument>, unsigned int, swift::DiagnosticFormatOptions, llvm::raw_ostream&)","signatureAssert":"Assertion failed: (detail::isPresent(Val) && \"dyn_cast on a non-existent value\"), function dyn_cast","signatureNext":"DiagnosticEngine::formatDiagnosticText"}
// RUN: not --crash %target-swift-frontend -emit-sil -language-mode 6 -default-isolation MainActor %s
protocol a {
  func b<c>(d: c) -> Self
}
func e(f: a) {
  lazy var a = {
    let g: (Int) -> a = f.b
  }
}
