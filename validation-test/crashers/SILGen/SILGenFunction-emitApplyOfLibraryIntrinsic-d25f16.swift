// {"kind":"emit-silgen","original":"e801673d","signature":"swift::Lowering::SILGenFunction::emitApplyOfLibraryIntrinsic(swift::SILLocation, swift::SILDeclRef, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureNext":"PatternMatchEmission::emitSpecializedDispatch"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a<b> {
}
enum c<d>: ~Escapable {
  case e
  case f(d)
}
func g<b>(
  h: c<a<b>>
) {
  switch h {
  case let i:
    break
  case .f(var j):
    j
  }
}
