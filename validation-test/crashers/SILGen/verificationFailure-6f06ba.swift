// {"kind":"emit-silgen","original":"e87df343","primaryIdx":1,"signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::canExtractExecutorFrom","splits":[59]}
// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: not --crash %target-swift-frontend -emit-silgen %t/main.swift -primary-file %t/x1.swift
//--- main.swift
@globalActor struct GlobalResilient {
  static let shared
}
//--- x1.swift
@GlobalResilient func a<b>() async -> b {
}
