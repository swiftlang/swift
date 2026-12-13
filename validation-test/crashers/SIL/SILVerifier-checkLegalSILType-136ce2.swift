// {"extraArgs":["-O"],"kind":"emit-sil","signature":"void llvm::function_ref<void (swift::CanType)>::callback_fn<(anonymous namespace)::SILVerifier::checkLegalSILType(swift::SILFunction*, swift::CanType, swift::SILInstruction*)::'lambda'(swift::CanType)>(long, swift::CanType)","signatureNext":"CanType::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
enum a<b> {
  case c(b)
  case d(b, Error)
}
enum e: Error {
  case v
}
protocol f {
}
class g<h> {
}
func i<b, j>(_ k: b) -> j? {
  k as? j
}
class l {
  class func m(_ k: AnyObject) -> Self? {
    i(k)
  }
}
class n: l {
}
@available(SwiftStdlib 6.0, *)
struct o<each b> {
}
func p<b>(_ w: a<b>) -> b {
  switch w {
  case .c(let x):
    return x
  case .d(let y, _):
    return y
  }
}
func s<each b>(
  _ z: repeat a<each b>,
  af: AnyObject,
  ag: g<(l?, Error?)>
) -> (repeat each b) {
  for case .d(_, let ah) in repeat each z {
    if let ai = n.m(af) {
    }
  }
  return (repeat p(each z))
}
@available(SwiftStdlib 6.0, *)
func q<each b>(
  aj: o<repeat each b>
) -> () -> Bool {
  {
    true
  }
}
func r(_ k: Any) -> Bool {
  k is f
}
public func u(ak: AnyObject, al: Bool) -> Bool {
  let ag = g<(l?, Error?)>()
  let am = 0
  let t: a = al ? .c("") : .d(nil, e.v)
  s(t, af: ak, ag: ag)
  return r(am)
}
