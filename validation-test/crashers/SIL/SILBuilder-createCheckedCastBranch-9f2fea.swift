// {"extraArgs":["-O"],"kind":"emit-sil","original":"9b1f0abb","signature":"swift::SILBuilder::createCheckedCastBranch(swift::SILLocation, bool, swift::CheckedCastInstOptions, swift::SILValue, swift::CanType, swift::SILType, swift::CanType, swift::SILBasicBlock*, swift::SILBasicBlock*, swift::ValueOwnershipKind, swift::ProfileCounter, swift::ProfileCounter)","signatureAssert":"Assertion failed: ((!hasOwnership() || !failureBB->getNumArguments() || failureBB->getArgument(0)->getType() == op->getType()) && \"failureBB's argument doesn't match incoming argument type\"), function createCheckedCastBranch","signatureNext":"SILCloner::visitCheckedCastBranchInst"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -O %s
public class c {
}
public class e: c {
}
public struct d<g> {
}
public class f<i, h, l> {
}
public class j<i, h, l>: f<i, h, l> {
}
protocol k {
  associatedtype o: f<Int, m, n>
  associatedtype m
  associatedtype n
}
public struct q {
}
@inline(__always)
func p<t, u, v, r: f<t, u, v>>(
  _ s: f<t, u, v>,
  _: r.Type
) -> Bool {
  s is r
}
func x<w, r>(
  _ s: w,
  _: r
) -> Bool {
  s is r
}
func y<i: k>(
  s: i.o,
  _: i
) -> (Bool, Bool) {
  let a = p(s, j.self)
  let b = x(s, j<i, i, i>.self)
  return (a, b)
}
@available(SwiftStdlib 5.9, *)
struct z<each i> {
  var ad: (repeat f<Int, String, each i>)
  var ae: (repeat (each i, c))
  init(
    _ ad: repeat f<Int, String, each i>,
    ae: repeat (each i, c)
  ) {
    self.ad = (repeat each ad)
    self.ae = (repeat each ae)
  }
}
@inline(__always)
func af<l, r: f<Int, String, l>>(
  _ ag: f<Int, String, l>,
  _ ah: (l, c),
  _ ai: r.Type
) -> (l, Bool) {
  (ah.0, p(ag, ai))
}
@available(SwiftStdlib 5.9, *)
func aj<each i>(
  _ ak: z<repeat each i>
) -> (repeat (each i, Bool)) {
  (repeat af(
    each ak.ad,
    each ak.ae,
    j.self
  ))
}
@available(SwiftStdlib 5.9, *)
public func a(
  am: j<Int, String, e>,
  an: f<Int, String, d<q>>,
  ao: e,
  ap: c
) -> ((e, Bool), (d<q>, Bool)) {
  let ak = z(am, an, ae: (ao, ao), (d(), ap))
  return aj(ak)
}
