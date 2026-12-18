// {"extraArgs":["-O","-g"],"kind":"emit-irgen","original":"9beca900","signature":"(anonymous namespace)::IRGenDebugInfoImpl::emitVariableDeclaration(swift::irgen::IRBuilder&, llvm::ArrayRef<llvm::Value*>, swift::irgen::DebugTypeInfo, swift::SILDebugVariable, bool, swift::irgen::ArtificialKind, swift::irgen::AddrDbgInstrKind)","signatureAssert":"Assertion failed: (SizeInBits < getSizeInBits(Var) && \"piece covers entire var\"), function emitVariableDeclaration","signatureNext":"IRGenDebugInfo::emitVariableDeclaration"}
// RUN: not --crash %target-swift-frontend -emit-irgen -O -g %s
enum a: Error {
  case b
}
public protocol c {
  func d<e>(_: e)
}
extension c {
  @inline(__always)
  func f<w>(_ y: Error, z: w) {
    d(y)
  }
}
class g<h, i> {
  var j: i
  var aa: i {
    @storageRestrictions(initializes: j)
    init(k) {
      j = k
    }
    get {
      j
    }
  }
  init?(l: Any, m: i) {
    aa = m
  }
  func n(_: h) -> i {
    j
  }
}
class o: g<String, Error> {
  let ab: String
  override init?(l: Any, m: Error) {
    ab = ""
    super.init(l: l, m: m)
  }
  convenience init?(p: Bool, l: Any) {
    self.init(l: l, m: a.b)
  }
}
func q<r>(_ s: Any, as: r.Type) -> r? {
  if s is r {
    return s as? r
  }
  return nil
}
func x<t, u: g<String, t>>(
  _ ac: [String],
  ad ae: u
) -> [t] {
  ac.map(ae.n)
}
public func v(
  af: [String],
  l: Any,
  ag: c,
  y: Error
) -> [Error] {
  ag.f(y, z: af)
  guard let ah = o(p: false, l: l) else {
    return []
  }
  if let ai = q(l, as: String.self) {
    ag.f(ah.n(ai), z: ai)
  }
  let aj = x(af, ad: ah)
  return aj
}
