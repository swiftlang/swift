// {"extraArgs":["-O"],"kind":"emit-silgen","original":"515abf83","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"Mangle::ASTMangler::mangleConstructorEntity"}
// RUN: not --crash %target-swift-frontend -emit-silgen -o /dev/null -O %s
struct a {
}
func b(c: Int, d: inout a, e: Double) -> Double {
}
@available(SwiftStdlib 6.2, *)
struct f {
  var g: [0x7FFF_FFFF_FFFF_FFFF of (inout a, Double) -> Double]
}
@available(SwiftStdlib 6.2, *)
actor h {
  init() {
    f(
      g: .init(repeating: { i, j in
        b(c: 0, d: &i, e: j)
      }))
  }
}
