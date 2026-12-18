// {"extraArgs":["-enable-library-evolution","-experimental-lazy-typecheck"],"kind":"emit-silgen","signature":"swift::Lowering::TypeConverter::getTypeLowering(swift::SILType, swift::TypeExpansionContext, swift::CanGenericSignature)","signatureAssert":"Assertion failed: (sig || !type.getASTType()->hasTypeParameter()), function getTypeLowering","signatureNext":"LowerType::visitSILPackType"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -enable-library-evolution -experimental-lazy-typecheck %s
open class a<each b> {
  public init(c: repeat each b) {
  }
}
open class d<each e>: a<Int, repeat each e> {
}
