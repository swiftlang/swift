// {"kind":"typecheck","original":"abb8a511","signature":"diagnoseContextualFunctionCallGenericAmbiguity(swift::constraints::ConstraintSystem&, llvm::ArrayRef<std::__1::pair<swift::constraints::Solution const*, swift::constraints::ConstraintFix const*>>, llvm::ArrayRef<std::__1::pair<swift::constraints::Solution const*, swift::constraints::ConstraintFix const*>>)","signatureAssert":"Assertion failed: (idx < size()), function operator[]","signatureNext":"ConstraintSystem::diagnoseAmbiguityWithFixes"}
// RUN: not --crash %target-swift-frontend -typecheck %s
func a<b>(_: String...,
() -> b
) -> b
let _: Bool = a("",  "") {
