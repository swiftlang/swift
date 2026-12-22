// {"extraArgs":["-O"],"kind":"emit-irgen","original":"60fba973","signature":"buildMethodDescriptorFields(swift::irgen::IRGenModule&, swift::SILVTable const*, swift::SILDeclRef, swift::irgen::ConstantStructBuilder&, swift::ClassDecl*)","signatureAssert":"Assertion failed: (entry->getKind() == SILVTable::Entry::Kind::Normal), function buildMethodDescriptorFields","signatureNext":"ClassContextDescriptorBuilder::layout"}
// RUN: not --crash %target-swift-frontend -emit-irgen -O %s
protocol a {
  var b: Int {
    get
  }
}
protocol c: a {
}
struct d<e> {
  let f: e
}
class g<e> {
  func k<h: c>(_: h, i: e) -> d<e> {
    d(f: i)
  }
}
class j: g<Int> {
  override func k<h: a>(_ l: h, i: Int) -> d<Int> {
    d(f: l.b)
  }
}
@_optimize(none)
func q<h: c, m, n>(
  l: h,
  p: m,
  o: n
) {
  let r: g = j()
  r.k(l, i: 2)
}
