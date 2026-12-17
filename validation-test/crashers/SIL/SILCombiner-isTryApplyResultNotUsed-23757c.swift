// {"extraArgs":["-O"],"kind":"emit-sil","original":"10050887","signature":"swift::SILCombiner::isTryApplyResultNotUsed(llvm::SmallVector<swift::SILInstruction*, 4u>&, swift::TryApplyInst*)","signatureAssert":"Assertion failed: (!Val.isNull() && \"can't index into an empty vector\"), function operator[]","signatureNext":"SILCombiner::legacyVisitTryApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
enum a<b> {
  enum c<d> {
    enum e<f>: Error {
      case t(g: f, h: Int)
      case u(b)
    }
  }
}
protocol i {
  associatedtype j
  func v<f>(
    k: () throws(f) -> j
  ) throws -> j
}
class m<b, j>: i {
  let n: b
  init(n: b) {
    self.n = n
  }
  func v<f>(
    k w: () throws(f) -> j
  ) throws -> j {
    do {
      return try w()
    }
  }
  func l<f>(
    w: () throws(f) -> j
  ) throws(a<b>.c<j>.e<f>) -> j {
    do {
      return try w()
    } catch {
      throw .t(g: error, h: 0)
    }
  }
}
class o<b, j>: m<b, j> {
}
enum p {
}
@_effects(readonly)
func q<r: i>(
  x: r,
  y: r.j,
  z: Bool
) throws(a<r>.c<r>.e<p>) {
}
let s = o<String, Int>(n: "")
do {
  try q(x: s, y: 0, z: true)
} catch {
}
