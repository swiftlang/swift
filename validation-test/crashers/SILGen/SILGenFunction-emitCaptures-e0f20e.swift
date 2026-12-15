// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenFunction::emitCaptures(swift::SILLocation, swift::SILDeclRef, swift::Lowering::CaptureEmission, llvm::SmallVectorImpl<swift::Lowering::ManagedValue>&)","signatureAssert":"Assertion failed: (addr->getType().isAddress() && \"no address for captured var!\"), function emitCaptures","signatureNext":"Lowering::SILGenFunction::emitClosureValue"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
enum c {
  case p(Int, Int)
  case q(Int, Int)
  case e
}
indirect enum f<g> {
  case h(g)
  case r(f, c)
}
func i<g: Equatable>(d: f<g>, j: c, b: Bool?, l: g) -> Int {
  switch (d, j, b) {
  case let k:
    k
  case (.h(let m), .p(var a, let n), nil),
    (
      .r(.h(let m), .q(let n, var a)), .e,
      .some
    ) where m == l && a > n:
    return 0
  }
}
