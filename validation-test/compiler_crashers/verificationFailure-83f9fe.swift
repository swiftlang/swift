// {"extraArgs":["-O","-sil-verify-all"],"kind":"emit-sil","original":"6ba7f76a","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitPackElementSetInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O -sil-verify-all %s
public protocol c {
  associatedtype d
  func x() -> d
}
typealias e<each f> = (repeat each f)
@available(SwiftStdlib 6.0, *)
struct g<each f: c> {
  let h: () -> e<repeat (each f).d>
  init(_ i: repeat each f) {
    h = {
      (repeat (each i).x())
    }
  }
  func y() -> e<repeat (each f).d> {
    h()
  }
}
@MainActor
func j(_: Int) {
}
@available(SwiftStdlib 6.0, *)
func k<each f: c>(
  _ i: repeat each f
) -> () -> e<repeat (each f).d> {
  {
    (repeat (each i).x())
  }
}
@available(SwiftStdlib 6.0, *)
func l<each f: c>(
  i: repeat each f
) -> e<repeat (each f).d> {
  let z = k(repeat each i)
  return z()
}
@available(SwiftStdlib 6.0, *)
public actor m<each f: c> {
  var ae: g<repeat each f>
  init(_ i: repeat each f) {
    ae = g(repeat each i)
  }
  func n(o af: Int) async -> e<repeat (each f).d> {
    var ab = af
    let p = withUnsafePointer(to: ab) { ag in
      ag.pointee < 0
    }
    if p {
      await j(ab)
    }
    return ae.y()
  }
  public func q(i: repeat each f) {
    ae = g(repeat each i)
  }
}
struct r: c {
  let ah: Int
  init(_ ah: Int) {
    self.ah = ah
  }
  func x() -> Int {
    1
  }
}
struct s<w: c, t: c>: c {
  let ai: w
  let aj: t
  init(_ ai: w, _ aj: t) {
    self.ai = ai
    self.aj = aj
  }
  func x() -> (w.d, t.d) {
    x()
  }
}
@available(SwiftStdlib 6.0, *)
public func u(ak: Bool) async -> (Int, (Int, Int)) {
  let a = r(0)
  let b = s(r(0), r(0))
  let al = m(a, b)
  let v = await al.n(
    o: ak ? 1 : 0
  )
  return v
}
