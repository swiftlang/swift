// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitApplyOfLibraryIntrinsic(swift::SILLocation, swift::SILDeclRef, swift::SubstitutionMap, llvm::ArrayRef<swift::Lowering::ManagedValue>, swift::Lowering::SGFContext)","signatureNext":"Lowering::SILGenFunction::emitThrow"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
func a<b>(
  c: b = {
    do throws(Int) {
      throw 1
    } catch {
    }
  }
) {
}
