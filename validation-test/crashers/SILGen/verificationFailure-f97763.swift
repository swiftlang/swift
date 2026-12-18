// {"kind":"emit-silgen","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitWitnessMethodInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
public protocol a {
  associatedtype b: c
}
public protocol d {
  associatedtype e: a where e.b == Self
  associatedtype f
  associatedtype g
  func h(_: f, i: e) -> g
}
public protocol c: d {
}
protocol j {
  associatedtype k
  func l() -> k
}
struct m: c {
  struct e: a {
    typealias b = m
  }
  func h(_: Int, i: e) {
  }
}
struct n: c {
  struct e: a {
    typealias b = n
  }
  func h(_: String, i: e) {
  }
}
struct o: c {
  struct e: a {
    typealias b = o
  }
  func h(_: Double, i: e) {
  }
}
func u<p: j, q: c>(
  s: p,
  r: q,
  t: q.e
) where p.k == q.f {
  r.h(s.l(), i: t)
}
