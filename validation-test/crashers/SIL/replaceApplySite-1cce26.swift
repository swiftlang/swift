// {"kind":"emit-sil","original":"61560e4d","signature":"replaceApplySite(swift::SILBuilder&, swift::SILPassManager*, swift::SILLocation, swift::ApplySite, swift::SILValue, swift::SubstitutionMap, llvm::ArrayRef<swift::SILValue>, swift::SILFunctionConventions, llvm::ArrayRef<swift::SILValue>, swift::SILValue)","signatureNext":"devirtualizeClassMethod"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
class a<b> {
  func c(i: (b) -> b) throws -> a? {
  }
}
class d: a<Int> {
  init(e: Int) {
  }
  override func c(i: (Int) -> Int) throws -> d {
  }
}
class f: d {
  override func c(i: (Int) -> Int) -> f {
  }
}
func j(g: Int) {
  do {
    let h: d = f(e: g)
    try h.c {
      $0
    }
  } catch {
  }
}
