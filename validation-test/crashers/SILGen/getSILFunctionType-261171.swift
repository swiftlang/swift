// {"kind":"emit-silgen","original":"47095121","signature":"getSILFunctionType(swift::Lowering::TypeConverter&, swift::TypeExpansionContext, swift::Lowering::AbstractionPattern, swift::CanTypeWrapper<swift::AnyFunctionType>, swift::SILExtInfoBuilder, (anonymous namespace)::Conventions const&, swift::ForeignInfo const&, std::__1::optional<swift::SILDeclRef>, std::__1::optional<swift::SILDeclRef>, std::__1::optional<swift::SubstitutionMap>, swift::ProtocolConformanceRef)","signatureAssert":"Assertion failed: (!type->hasLocalArchetype() || (genericSig && origGenericSig && !genericSig->isEqual(origGenericSig))), function lowerCaptureContextParameters","signatureNext":"getNativeSILFunctionType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<each b: Equatable>() -> ((repeat each b)) -> Void {
  { c in
    repeat (false || (false || each c != each c))
  }
}
