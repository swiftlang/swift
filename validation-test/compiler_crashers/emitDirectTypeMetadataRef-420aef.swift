// {"extraArgs":["-enable-sil-opaque-values"],"kind":"emit-ir","original":"d7d633e4","signature":"emitDirectTypeMetadataRef(swift::irgen::IRGenFunction&, swift::CanType, swift::irgen::DynamicMetadataRequest)","signatureNext":"IRGenFunction::emitTypeMetadataRef"}
// RUN: not --crash %target-swift-frontend -emit-ir -enable-sil-opaque-values %s
protocol a {
  associatedtype b
  func c() -> b
}
enum d<e: a> {
  typealias f = d
  case n
  indirect case q(e, f?)
  case g
  init(h: e) {
    self = .q(h, nil)
  }
  func i<o>() -> d where o == e {
    switch self {
    case .n:
      return .n
    case .q(let j, _):
      let k = j
      return d(h: k)
    case .g:
      return .n
    }
  }
  func r() -> e? {
    switch self {
    case let l:
      guard let s = l else {
      }
      switch s {
      default:
        return nil
      }
    }
  }
}
func p<e>(m: d<e>) -> e? {
  if case .q(let h, _) = m {
    h.c as! e
  }
  return nil
}
