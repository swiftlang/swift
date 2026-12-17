// {"kind":"emit-silgen","original":"991298c0","signature":"swift::Lowering::SILGenFunction::emitApplyWithRethrow(swift::SILLocation, swift::SILValue, swift::SILType, swift::SubstitutionMap, llvm::ArrayRef<swift::SILValue>)","signatureAssert":"Assertion failed: (outerErrorType == SILType::getExceptionType(getASTContext())), function emitApplyWithRethrow","signatureNext":"buildThunkBody"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null %s
protocol a {
}
protocol b: Error {
}
class c: b {
}
class f: c {
}
extension a {
  func d() -> (Int) throws(c) -> a {
    let e: (Any) throws(f) -> Self
    return e
  }
}
