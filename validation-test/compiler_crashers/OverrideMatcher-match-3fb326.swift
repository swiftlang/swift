// {"kind":"typecheck","signature":"(anonymous namespace)::OverrideMatcher::match((anonymous namespace)::OverrideCheckingAttempt)","signatureAssert":"Assertion failed: ((Current == End || Op(*Current)) && \"Not primed!\"), function OptionalTransformIterator","signatureNext":"checkPotentialOverrides"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol P2: P1 {
  @differentiable(reverse)
  func f()
}
protocol P1 {
  @differentiable(reverse)
  func f()
}
