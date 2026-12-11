// {"extraArgs":["-O"],"kind":"emit-sil","signature":"(anonymous namespace)::TypeDependentOperandCollector::addTo(llvm::SmallVectorImpl<swift::SILValue>&, swift::SILInstructionContext)","signatureAssert":"Assertion failed: (!empty()), function back","signatureNext":"collectTypeDependentOperands"}
// RUN: not --crash %target-swift-frontend -emit-sil -O %s
enum a<b> {
  case l
  indirect case c(a)
}
public class d<e> {
  var f: [e]
  init(f: [e]) {
    self.f = f
  }
  func g(h: Any) -> Any? {
    guard let m = h as? a<Self> else {
      return nil
    }
    switch m {
    case .l:
      return a<Self>.c
    case let i:
      return 0
    }
  }
}
public class e: d<String> {
  public func n(o: Any) -> Any {
    let k = g
    let j = o
    return j
  }
}
