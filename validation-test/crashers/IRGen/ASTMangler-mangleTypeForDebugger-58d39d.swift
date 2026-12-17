// {"extraArgs":["-g"],"kind":"emit-irgen","original":"29411635","signature":"swift::Mangle::ASTMangler::mangleTypeForDebugger(swift::Type, swift::GenericSignature)","signatureNext":"IRGenDebugInfoImpl::getMangledName"}
// RUN: not --crash %target-swift-frontend -emit-irgen -g %s
protocol a {
  static func b() -> Int
}
class c {
  func k() {
  }
}
class e<f> {
  let m: f
  init(m: f) {
    self.m = m
  }
}
func g<d: a>(h: d.Type) -> Int {
  let i = e(m: { l in
    c.k(l)
  })
  let j = e(m: c.k)
  let n = (i, j)
  return h.b()
}
