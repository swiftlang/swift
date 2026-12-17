// {"extraArgs":["-O"],"kind":"emit-sil","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifier::verifyPackElementType"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
protocol a {
  associatedtype b
  func c() -> b
}
extension Int: a {
  func c() {
  }
}
struct d: a {
  func c() -> some Any {
    Int.self
  }
}
func e<each j: a>(_ f: repeat each j) {
  let g = (repeat (each f).c())
  for i in repeat each g {
    print(i)
  }
}
public func h() {
  e(d(), 1)
}
