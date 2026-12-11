// {"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::Lowering::AbstractionPattern, swift::Type, swift::TypeExpansionContext)","signatureAssert":"Assertion failed: (false), function verifyTrivialLowering","signatureNext":"emitIndirectResultParameters"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
func a<b: BitwiseCopyable>(c: b) -> some BitwiseCopyable {
  c
}
