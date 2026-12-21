// {"kind":"emit-silgen","original":"4b0093a4","signature":"(anonymous namespace)::MemoryLifetimeVerifier::require(llvm::SmallBitVector const&, llvm::Twine const&, swift::SILInstruction*, bool)","signatureNext":"MemoryLifetimeVerifier::requireBitsSet"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
protocol b {
  associatedtype c
  consuming func d(e: c) async
}
actor f: b {
  func d(e: a) {
  }
}
