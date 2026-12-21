// {"kind":"typecheck","original":"948686ff","signature":"(anonymous namespace)::ActorIsolationChecker::perform62AutoclosureCurryThunkChecking(swift::ApplyExpr*, swift::AutoClosureExpr*)","signatureAssert":"Assertion failed: (!IsolationCrossing.has_value() && \"IsolationCrossing should not be set twice\"), function setIsolationCrossing","signatureNext":"ActorIsolationChecker::walkToExprPre"}
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  @MainActor
  func b { func c(() -> Int = {
  0 b
