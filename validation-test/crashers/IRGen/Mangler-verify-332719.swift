// {"extraArgs":["-O"],"kind":"emit-irgen","original":"3e7b1159","signature":"swift::Mangle::Mangler::verify(llvm::StringRef, swift::Mangle::ManglingFlavor)","signatureNext":"IRGenModule::getOrCreateOutlinedDestroyFunction"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O %s
@available(SwiftStdlib 6.2, *)
enum a<let b: Int, c> {
  case d([b of c])
  case e([c])
  case m
}
class f {
}
@available(SwiftStdlib 6.2, *)
public func g<h, i>(
  n: h,
  j: i
) {
  if let k = 0 {
    var l = a<9_223_372_036_854_775_807, f>.e([])
    l = .m
  }
}
