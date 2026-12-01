// {"kind":"emit-sil","original":"dddcce43","signature":"swift::verificationFailure(llvm::Twine const&, swift::SILInstruction const*, llvm::function_ref<void (swift::SILPrintContext&)>)","signatureNext":"SILVerifierBase::visitAssignOrInitInst"}
// RUN: not --crash %target-swift-frontend -emit-sil %s
protocol a {
  init(b: Int)
}
extension a {
  init(c: Int) {
    self.init(b: 1)
  }
}
class d: a {
  var e: d
  var i: (String, ())
  required init(b: Int) {
    fatalError()
  }
  var f: (d, (String, ())) {
    @storageRestrictions(initializes: e, i)
    init(g) {
      e = g.0
      i = g.1
    }
    get {
      (e, i)
    }
  }
  convenience init(h: d, b: Int) {
    self.init(c: b)
    f = (h, ("", ()))
  }
}
