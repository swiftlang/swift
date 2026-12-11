// {"kind":"emit-sil","original":"10c70528","signature":"(anonymous namespace)::CapturePromotionPass::processFunction(swift::SILFunction*, llvm::SmallVectorImpl<swift::SILFunction*>&)","signatureNext":"CapturePromotionPass::run"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
protocol a: RawRepresentable where RawValue: FixedWidthInteger {
}
struct b<c, d> {
}
struct e<f: a, g> {
  var h: [f.RawValue: Sendable]?
}
enum i: UInt16, a {
  case n
}
struct j {
}
func k<f, g>() -> b<f, g> {
  var l = e<i, j>()
  let o: @Sendable (b<i, j>) -> Void = { m in
    l
  }
  l.h = [i.n.rawValue: o]
}
