// {"extraArgs":["-O"],"kind":"emit-sil","original":"a90ccb8f","signature":"swift::Mangle::GenericSpecializationMangler::mangleForDebugInfo(swift::GenericSignature, swift::SubstitutionMap, swift::GenericSignature, bool)","signatureNext":"TypeSubstCloner::remapParentFunction"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
public enum a {
}
public struct b<c, d> {
  struct e {
  }
  public enum f {
    case g
  }
  let h: () -> e
  init(h: @escaping () -> e) {
    self.h = h
  }
}
@available(SwiftStdlib 6.2, *)
enum i<let r: Int, d> {
  case s
  case j([d])
}
@available(SwiftStdlib 6.2, *)
func k<let r: Int, d>(_ l: i<r, d>) -> Int {
  switch l {
  case .s:
    return r
  case .j:
    return r
  }
}
@available(SwiftStdlib 6.2, *)
public struct q<d> {
  public func m(
    t: b<a, d>.f,
    n: b<a, d>.f,
    o: d
  ) {
    p(t, n, o: o)
  }
  func p(
    _: b<a, d>.f,
    _ n: b<a, d>.f,
    o: d
  ) -> Int {
    let l = i<0x7FFF_FFFF_FFFF_FFFF, d>.j([])
    k(l)
    return n.hashValue
  }
}
