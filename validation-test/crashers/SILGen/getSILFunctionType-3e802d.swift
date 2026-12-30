// {"extraArgs":["-enable-library-evolution"],"kind":"emit-silgen","original":"98284b3e","signature":"getSILFunctionType(swift::Lowering::TypeConverter&, swift::TypeExpansionContext, swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::AnyFunctionType>, swift::SILExtInfoBuilder, (anonymous namespace)::Conventions const&, swift::ForeignInfo const&, std::__1::optional<swift::SILDeclRef>, std::__1::optional<swift::SILDeclRef>, std::__1::optional<swift::SubstitutionMap>, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (!loweredTL.isAddressOnly()), function lowerCaptureContextParameters","signatureNext":"getNativeSILFunctionType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution %s
public enum a<b> {
}
@available(SwiftStdlib 6.4, *)
func c<d>(e: Ref<a<d>>) {
  {
    e
  }()
}
