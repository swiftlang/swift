// {"extraArgs":["-cxx-interoperability-mode=default","-emit-clang-header-min-access","internal","-emit-clang-header-path","/dev/null"],"kind":"typecheck","original":"906612c1","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILFunction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::verifySILFunctionType"}
// RUN: not --crash %target-swift-frontend -typecheck -cxx-interoperability-mode=default -emit-clang-header-min-access internal -emit-clang-header-path /dev/null %s
class a<b> {
}
struct c<b> {
  var d, e, f, g: Int64
  var h: Int64
}
func i() -> sending (a<c<Int32>>, () -> c<Int32>) {
}
