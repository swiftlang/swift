// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitCaptures(swift::SILLocation, swift::SILDeclRef, swift::Lowering::CaptureEmission, llvm::SmallVectorImpl<swift::Lowering::ManagedValue>&)","signatureAssert":"Assertion failed: (val->getType().isAddress() && \"no address for captured var!\"), function emitCaptures","signatureNext":"Lowering::SILGenFunction::emitClosureValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum a: ~Copyable {
  case b
}
struct c: ~Copyable {
  var g: a
  func d() {
    switch g {
    case let e:
      let f = {
        e
      }
    }
  }
}
