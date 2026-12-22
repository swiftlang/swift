// {"kind":"emit-silgen","signature":"swift::SILFunctionType::SILFunctionType(swift::GenericSignature, swift::SILExtInfo, swift::SILCoroutineKind, swift::ParameterConvention, llvm::ArrayRef<swift::SILParameterInfo>, llvm::ArrayRef<swift::SILYieldInfo>, llvm::ArrayRef<swift::SILResultInfo>, std::__1::optional<swift::SILResultInfo>, swift::SubstitutionMap, swift::SubstitutionMap, swift::ASTContext const&, swift::RecursiveTypeProperties, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (!result.getInterfaceType()->hasArchetype() && \"interface type of result should not contain context archetypes\"), function SILFunctionType","signatureNext":"SILFunctionType::get"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
@available(SwiftStdlib 6.0, *)
struct a<each b> {
  init(_: repeat each b) {
  }
}
@available(SwiftStdlib 6.0, *)
func c<each b, d>(
  _: a<repeat each b>,
  _: @autoclosure () -> (repeat each b) -> d
) {
}
@available(SwiftStdlib 6.0, *)
func e<each b>(
  _ h: repeat each b,
  f: @escaping (repeat each b) -> Int
) {
  let i = a(repeat each h)
  c(i, f)
  e(1, "", true) { g, _, j in
    0
  }
}
