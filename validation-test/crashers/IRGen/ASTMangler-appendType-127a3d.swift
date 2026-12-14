// {"kind":"emit-irgen","signature":"swift::Mangle::ASTMangler::appendType(swift::Type, swift::GenericSignature, swift::ValueDecl const*)","signatureNext":"IRGenMangler::withSymbolicReferences"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
class a {
  func b(l: @escaping (a) -> Void) {
  }
}
class c<e>: a {
  let d: e
  init(d: e) {
    self.d = d
  }
  override func b(l: @escaping (c) -> Void) {
  }
}
func f<e>(_ m: a, n: e.Type) -> c<e>? {
  m as? c
}
func g<each e>(
  o: a,
  h: repeat each e
) -> [String] {
  var i: [String] = []
  for p in repeat each h {
    if let q = f(o, n: type(of: p)) {
      q.b { j in }
    }
  }
  return i
}
