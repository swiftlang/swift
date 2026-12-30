// {"extraArgs":["-language-mode","6","-O","-sil-verify-all"],"kind":"emit-sil","original":"a80d11c2","signature":"void llvm::function_ref<void (swift::CanType)>::callback_fn<(anonymous namespace)::SILVerifier::checkLegalSILType(swift::SILFunction*, swift::CanType, swift::SILInstruction*)::'lambda'(swift::CanType)>(long, swift::CanType)","signatureNext":"CanType::visit"}
// RUN: not --crash %target-swift-frontend -emit-sil -o /dev/null -language-mode 6 -O -sil-verify-all %s
protocol a {
  init()
}
extension a {
  @inline(__always)
  static func d<e>(
    ak: e,
    aa: ((e) -> Void)?
  ) -> Self {
    let f = Self()
    return f
  }
}
class t: a {
  required init() {
  }
}
class g: t {
}
struct i<u> {
  var j: u
  init(_ j: u) {
    self.j = j
  }
  var k: u {
    _read {
      let ab = j
      yield ab
    }
  }
}
struct l<e> {
  var ac: a
  var ad: a {
    _read {
      let h = ac
      yield h
    }
  }
  func callAsFunction(_: e) -> a {
    let ae = ad
    return ae
  }
}
func m(
  f: inout Error,
  n: t,
  ag: t
) -> a {
  let o = ag
  return o
}
func v(
  af: Error,
  b: t,
  c: t
) -> a {
  var p = af
  var ah = i(m)
  let ai = ah.k(&p, b, c)
  return ai
}
func z<q>(
  _: q,
  ac: a
) -> a {
  ac
}
func r<q>(
  _: Error,
  _: q,
  ac: a
) -> a {
  ac
}
func w(
  ak: Error,
  ac: a
) -> a {
  let x = z(ak, ac: ac)
  let s = r(ak, 2, ac: x)
  var aj = l<Error>(ac: s)
  return aj(ak)
}
public func y(
  ak: Error
) {
  g
    .d(ak: ak, aa: nil)
}
