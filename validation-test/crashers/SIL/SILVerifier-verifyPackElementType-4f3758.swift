// {"extraArgs":["-O"],"kind":"emit-sil","signature":"(anonymous namespace)::SILVerifier::verifyPackElementType(llvm::ArrayRef<swift::CanType>, swift::AnyPackIndexInst*, swift::CanType, bool)","signatureAssert":"Assertion failed: (ty->isLegalSILType() && \"constructing SILType with type that should have been \" \"eliminated by SIL lowering\"), function SILType","signatureNext":"SILVerifierBase::visitTuplePackElementAddrInst"}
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
