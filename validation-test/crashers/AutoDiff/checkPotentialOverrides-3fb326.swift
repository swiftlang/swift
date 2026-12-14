// {"kind":"typecheck","signature":"checkPotentialOverrides(swift::ValueDecl*, llvm::TinyPtrVector<swift::ValueDecl*>&, bool)","signatureAssert":"Assertion failed: ((Current == End || Op(*Current)) && \"Not primed!\"), function OptionalTransformIterator","signatureNext":"checkOverrides"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol P2: P1 {
  @differentiable(reverse)
  func f()
}
protocol P1 {
  @differentiable(reverse)
  func f()
}
