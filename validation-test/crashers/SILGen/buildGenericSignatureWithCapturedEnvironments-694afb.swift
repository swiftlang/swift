// {"kind":"emit-silgen","original":"306396a2","signature":"swift::buildGenericSignatureWithCapturedEnvironments(swift::ASTContext&, swift::GenericSignature, llvm::ArrayRef<swift::GenericEnvironment*>)","signatureNext":"IndirectOpenedSelfResultPlan::gatherIndirectResultAddrs"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
class a {
}
class b {
}
protocol c {
  associatedtype e: c
}
struct d<g>: c {
  typealias e = d<d>
}
protocol f {
  associatedtype i: c
  associatedtype h
  func l() -> h
}
protocol j<i>: f where h: a {
}
func k(n: j<d<b>>) {
  let m = n.l
}
