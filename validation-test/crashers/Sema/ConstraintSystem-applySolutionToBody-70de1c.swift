// {"kind":"typecheck","original":"0ca20e45","signature":"swift::constraints::ConstraintSystem::applySolutionToBody(swift::AnyFunctionRef, swift::constraints::SyntacticElementTargetRewriter&)","signatureAssert":"Assertion failed: (!empty()), function back","signatureNext":"ConstraintSystem::applySolution"}
// RUN: not --crash %target-swift-frontend -typecheck %s
{ a -> Void! in
} {
}
