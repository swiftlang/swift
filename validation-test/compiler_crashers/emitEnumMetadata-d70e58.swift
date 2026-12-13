// {"kind":"emit-irgen","original":"7ea6bbca","signature":"swift::irgen::emitEnumMetadata(swift::irgen::IRGenModule&, swift::EnumDecl*)","signatureAssert":"Assertion failed: ((!enumTI.isFixedSize(ResilienceExpansion::Minimal) || enumDecl->isGenericContext()) && \"non-generic, non-resilient enums don't need payload size in metadata\"), function getConstantPayloadSize","signatureNext":"IRGenModule::emitEnumDecl"}
// RUN: not --crash %target-swift-frontend -emit-irgen %s
protocol a {
  func b() -> Int
}
protocol c {
  associatedtype d: a
  var e: d {
    get
  }
}
struct f: a {
  let g: Int
  func b() -> Int {
    g
  }
}
struct p: c {
  let e: f
}
protocol h {
  associatedtype i
  var j: i {
    get
  }
}
struct k: h {
  var j: some c {
    p(e: f(g: 2))
  }
}
enum l {
  case t(Int)
  case u(a, Int, () -> Int)
  case v(k.i, Int)
  func m() -> Int {
    switch self {
    case .t(let w):
      return w
    case .u(_, let w, _):
      return w
    case .v(_, let w):
      return w
    }
  }
  func n() -> () -> Int {
    switch self {
    case .t(let w):
      return {
        w
      }
    case .u(let s, let w, let x):
      return {
        x()
      }
    case .v(let y, let w):
      let o = y.e.b()
      return {
        o
      }
    }
  }
}
func q(
  x: @escaping () -> Int
) -> () -> Int {
  let r = x
  return {
    r()
  }
}
