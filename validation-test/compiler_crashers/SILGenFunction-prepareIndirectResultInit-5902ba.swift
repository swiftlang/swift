// {"kind":"emit-silgen","original":"c025237d","signature":"swift::Lowering::SILGenFunction::prepareIndirectResultInit(swift::SILLocation, swift::Lowering::AbstractionPattern, swift::CanType, llvm::SmallVectorImpl<swift::SILValue>&, llvm::SmallVectorImpl<swift::DiverseStackBase::stable_iterator>&)","signatureAssert":"Assertion failed: (allResults.empty()), function prepareIndirectResultInit","signatureNext":"Lowering::SILGenFunction::emitReturnExpr"}
// RUN: not --crash %target-swift-frontend -emit-silgen %s
struct a {
  class b {
    var e: a
    var c: a {
      @storageRestrictions(initializes: e)
      init(d) {
        return
        e = d
      }
      get {
      }
    }
    init() {
    }
  }
}
