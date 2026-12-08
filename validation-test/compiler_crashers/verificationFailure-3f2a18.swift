// {"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::checkKeyPathInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
struct b: Hashable {
  let c: a
  static func == (d: Self, e: Self) -> Bool {
  }
  func hash(into: inout Hasher) {
  }
}
struct f {
  subscript(g: b) -> Int {
  }
  func compute(g: borrowing b) {
    let h = \f[g]
  }
}
