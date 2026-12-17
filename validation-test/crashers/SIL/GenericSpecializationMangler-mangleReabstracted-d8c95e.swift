// {"extraArgs":["-O"],"kind":"emit-sil","original":"bc47baf5","signature":"swift::Mangle::GenericSpecializationMangler::mangleReabstracted(swift::SubstitutionMap, bool, llvm::SmallBitVector const&)","signatureNext":"GenericFuncSpecializer::GenericFuncSpecializer"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
@available(SwiftStdlib 6.2, *)
public struct a {
  var b: InlineArray<9_223_372_036_854_775_807, Int>
  var c: Int
  public init(d: Int) {
    b = .init(repeating: d)
    c = d
  }
}
