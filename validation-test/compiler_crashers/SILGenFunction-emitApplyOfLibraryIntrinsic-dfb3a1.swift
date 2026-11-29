// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitApplyOfLibraryIntrinsic(swift::SILLocation, swift::SILDeclRef, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitThrow"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
protocol c {
}
extension a: c {
}
func d(e: Int) {
  if e == 0 {
    do throws(c) {
      let b = a()
      throw b
    } catch {
    }
  }
}
