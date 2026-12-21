// {"kind":"emit-silgen","signature":"swift::Lowering::SILGenModule::useConformance(swift::SILInstruction*, swift::ProtocolConformanceRef)","signatureNext":"LazyConformanceEmitter::visitApplyInst"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
protocol a {
}
protocol b: a {
}
class c: b {
  init(d: Int) {
  }
}
protocol e {
  associatedtype f
  associatedtype g
  associatedtype h: Error
  func i(_: f) throws(h) -> g
}
class j<k: c>: e {
  func i(_ r: k) -> some b {
    r
  }
}
func l<m>(
  _: m
) {
}
func n<o: e, m>(
  s: o,
  t: m,
  u: a
) -> Result<o.g, o.h> {
  let p = j()
  let v = c(d: 2)
  let q = n(
    s: p, t: v, u: v
  )
  l(q)
}
