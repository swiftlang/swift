// {"extraArgs":["-O","-sil-verify-all"],"kind":"emit-sil","original":"354f4758","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitInitEnumDataAddrInst"}
// RUN: %target-swift-frontend -emit-sil -O -sil-verify-all %s
protocol a<b> {
  associatedtype b
  associatedtype c: AsyncSequence where c == b
  func d() -> c
}
protocol e {
}
enum f<g, j> {
  case h(g)
  case i(() -> a<g>)
}
func k<n, l>(
  m: l
) where n == l {
}
class o<b> {
  func z<n, l>(
    p: n,
    r: l
  ) -> (b) -> f<b, b> {
    f.h
  }
  func q(
    _ p: a,
    aa: e,
    ab: b
  ) async throws {
    for try await _ in p.d() {
      _ = f<b, b>.i
    }
  }
}
class s<b>: o<b> {
}
struct t {
}
struct x<u>: AsyncSequence, AsyncIteratorProtocol {
  var v: u?
  func next() -> u? {
    v
  }
  func makeAsyncIterator() -> Self {
    self
  }
}
struct w<l>: a {
  let ac: l
  func d() -> x<l> {
    x()
  }
}
struct y<l>: e {
}
public func d() async throws {
  let ad = t()
  let p = w(ac: d)
  let r = y<t>()
  let ae: o<t> = s()
  try await ae.q(p, aa: r, ab: ad)
}
