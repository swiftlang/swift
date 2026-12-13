// {"kind":"typecheck","original":"00333f9d","signature":"swift::constraints::RequirementFailure::RequirementFailure(swift::constraints::Solution const&, swift::Type, swift::Type, swift::constraints::ConstraintLocator*)","signatureAssert":"Assertion failed: (AffectedDecl), function RequirementFailure","signatureNext":"SuperclassRequirementFailure::SuperclassRequirementFailure"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a < b {
  struct c < e where b : a
    let d = c<Int, c>
