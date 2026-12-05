// {"kind":"typecheck","original":"948686ff","signature":"(anonymous namespace)::ActorIsolationChecker::perform62AutoclosureCurryThunkChecking(swift::ApplyExpr*, swift::AutoClosureExpr*)","signatureAssert":"Assertion failed: (!IsolationCrossing.has_value() && \"IsolationCrossing should not be set twice\"), function setIsolationCrossing","signatureNext":"ActorIsolationChecker::walkToExprPre"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
class a {
  @MainActor
  b { func c(() -> Int = {
  0 b
