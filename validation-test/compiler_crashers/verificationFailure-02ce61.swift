// {"kind":"emit-silgen","original":"153e3d90","primaryIdx":1,"signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitUncheckedRefCastInst","splits":[58]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen %t/main.swift -primary-file %t/x1.swift
//--- main.swift
class b<a> {
  func e() -> (Self, a)
}
class f: b<Int> {
}
//--- x1.swift
func a<b>(c: f) -> b {
  let d = c.e()
}
