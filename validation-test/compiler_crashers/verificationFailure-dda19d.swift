// {"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitTupleElementAddrInst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
protocol a {
  associatedtype b
  func c() throws -> b
}
@available(SwiftStdlib 6.0, *)
struct d<each e: a> {
  var f: (repeat each e)
  var g: (repeat (each e).b)
  init(h: repeat each e) throws {
    f = (repeat each h)
    g = (repeat try (each h).c())
  }
}
