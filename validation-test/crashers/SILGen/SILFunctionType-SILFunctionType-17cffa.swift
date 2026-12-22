// {"extraArgs":["-enable-testing"],"kind":"emit-silgen","original":"be52c34a","signature":"swift::SILFunctionType::SILFunctionType(swift::GenericSignature, swift::SILExtInfo, swift::SILCoroutineKind, swift::ParameterConvention, llvm::ArrayRef<swift::SILParameterInfo>, llvm::ArrayRef<swift::SILYieldInfo>, llvm::ArrayRef<swift::SILResultInfo>, std::__1::optional<swift::SILResultInfo>, swift::SubstitutionMap, swift::SubstitutionMap, swift::ASTContext const&, swift::RecursiveTypeProperties, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (!isa<PackExpansionType>(param.getInterfaceType()) && \"Cannot have a pack expansion directly as a parameter\"), function SILFunctionType","signatureNext":"SILFunctionType::get"}
// RUN: not --crash %target-swift-frontend -emit-silgen -enable-testing %s
class a {
  struct b {
    subscript<each c>(d: repeat each c) -> Int {
      get {
      }
      set {
      }
    }
  }
}
