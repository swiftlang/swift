// {"kind":"emit-sil","original":"7ee92a88","signature":"swift::Mangle::GenericSpecializationMangler::mangleReabstracted(swift::SubstitutionMap, bool, llvm::SmallBitVector const&)","signatureNext":"UsePrespecialized::run"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
@available(SwiftStdlib 6.2, *)
enum a<b> {
  case c(InlineArray<0x7FFF_FFFF_FFFF_FFFF, UInt64>)
}
@available(SwiftStdlib 6.2, *)
struct b {
  var d: UnsafeMutableRawPointer
  var e: a<b>
  init(d: UnsafeMutableRawPointer, e: a<b>) {
    self.d = d
    self.e = e
  }
  subscript() -> UInt64 {
    _read {
      switch e {
      case .c(let f):
        yield f[1]
      }
    }
  }
}
@available(SwiftStdlib 6.2, *)
func > (
  g: b,
  h: Bool
) -> UInt64 {
  let i: UInt64
  switch h {
  case true:
    i = 0
  case false:
    i = 1
  }
  return i
}
