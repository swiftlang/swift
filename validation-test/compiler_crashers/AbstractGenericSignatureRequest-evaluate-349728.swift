// {"kind":"typecheck","original":"a02d45fa","signature":"swift::AbstractGenericSignatureRequest::evaluate(swift::Evaluator&, swift::GenericSignatureImpl const*, llvm::SmallVector<swift::GenericTypeParamType*, 2u>, llvm::SmallVector<swift::Requirement, 2u>, swift::optionset::OptionSet<swift::DefaultRequirementFlags, unsigned char>) const","signatureNext":"AbstractGenericSignatureRequest::OutputType"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a {
  associatedtype b: a
}
protocol c {
  associatedtype b: c
  func d() -> a & c
}
