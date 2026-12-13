// {"kind":"emit-irgen","signature":"swift::irgen::emitArchetypeWitnessTableRef(swift::irgen::IRGenFunction&, swift::CanTypeWrapper<swift::ArchetypeType>, swift::ProtocolDecl*)","signatureAssert":"Assertion failed: (rootWTable && \"root witness table not bound in local context!\"), function emitArchetypeWitnessTableRef","signatureNext":"emitArchetypeTypeMetadataRef"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
infix operator +++
protocol a {
  static func +++ (b: Self, c: Self) -> Self
}
struct d<e>: a {
  var f: e
  init(_ f: e) {
    self.f = f
  }
  @_implements(a,+++(_:_:))
  static func g(b: d, c: d) -> d {
    d(c.f)
  }
}
func h<e: a>(_ i: e) -> some a {
  i
}
func m<e>(i: e, body: (e) -> e) -> e {
  i
}
func j<e>(
  _: e,
  _: (e, (e) -> e) -> e
) {
}
func k<l: AsyncSequence>(
  _: l,
  n: l.Element
) -> l.Element {
  var acc = n
  return acc
}
class o<l: AsyncSequence> where l.Element: a {
  let p: l
  init(p: l) {
    self.p = p
  }
  func r(n: l.Element) async -> l.Element {
    let acc = k(p, n: n)
    return await withThrowingTaskGroup { group in
      group.addTask {
        let q = h(n)
        j(q, m)
      }
      var s = acc
      return s
    }
  }
}
