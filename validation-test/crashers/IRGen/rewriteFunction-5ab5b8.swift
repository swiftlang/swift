// {"extraArgs":["-O"],"kind":"emit-irgen","original":"048d38c9","signature":"rewriteFunction((anonymous namespace)::StructLoweringState&, (anonymous namespace)::LoadableStorageAllocation&)","signatureAssert":"Assertion failed: (srcType == tgtType && \"Source and target type do not match\"), function rewriteFunction","signatureNext":"LoadableByAddress::run"}
// RUN: not --crash %target-swift-frontend -emit-irgen -o /dev/null -O %s
public struct a<b> {
  var c, d, e, f, g, h, i, j, k: b
  init(l: b) {
    c = l
    d = l
    e = l
    f = l
    g = l
    h = l
    i = l
    j = l
    k = l
  }
}
public struct m {
  var o: Int64
  public static var n: (a<m>, () -> a<m>)?
}
