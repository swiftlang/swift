// {"extraArgs":["-experimental-allow-module-with-compiler-errors"],"kind":"emit-module","original":"9d2758c6","signature":"recordDerivativeFunctionConfig(swift::serialization::Serializer&, swift::AbstractFunctionDecl const*, llvm::MapVector<swift::Identifier, llvm::SetVector<std::__1::pair<swift::Identifier, swift::GenericSignature>, llvm::SmallVector<std::__1::pair<swift::Identifier, swift::GenericSignature>, 4u>, llvm::SmallDenseSet<std::__1::pair<swift::Identifier, swift::GenericSignature>, 4u, llvm::DenseMapInfo<std::__1::pair<swift::Identifier, swift::GenericSignature>, void>>, 0u>, llvm::DenseMap<swift::Identifier, unsigned int, llvm::DenseMapInfo<swift::Identifier, void>, llvm::detail::DenseMapPair<swift::Identifier, unsigned int>>, llvm::SmallVector<std::__1::pair<swift::Identifier, llvm::SetVector<std::__1::pair<swift::Identifier, swift::GenericSignature>, llvm::SmallVector<std::__1::pair<swift::Identifier, swift::GenericSignature>, 4u>, llvm::SmallDenseSet<std::__1::pair<swift::Identifier, swift::GenericSignature>, 4u, llvm::DenseMapInfo<std::__1::pair<swift::Identifier, swift::GenericSignature>, void>>, 0u>>, 0u>, 0u>&)","signatureNext":"collectInterestingNestedDeclarations"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -emit-module -o /dev/null -experimental-allow-module-with-compiler-errors %s
{
  struct a {
    @differentiable()<#declaration#>
    b
  }
  &
}
