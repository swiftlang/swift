// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck","-experimental-skip-non-exportable-decls"],"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitRValueForStorageLoad(swift::SILLocation, swift::Lowering::ManagedValue, swift::CanType, bool, swift::AbstractStorageDecl*, swift::Lowering::PreparedArguments&&, swift::SubstitutionMap, swift::AccessSemantics, swift::Type, swift::Lowering::SGFContext, bool)","signatureAssert":"Assertion failed: (field->hasStorage() && \"Cannot directly access value without storage\"), function emitRValueForStorageLoad","signatureNext":"getOrCreateKeyPathGetter"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck -experimental-skip-non-exportable-decls %s
public enum S {
  @TaskLocal public static var (b, c) = (0, 0)
}
