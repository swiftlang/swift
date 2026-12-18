// {"kind":"typecheck","signature":"(anonymous namespace)::ExprRewriter::coerceToType(swift::Expr*, swift::Type, swift::constraints::ConstraintLocatorBuilder)","signatureAssert":"Assertion failed: (found && \"No opaque type archetype?\"), function coerceToType","signatureNext":"ExprWalker::rewriteTarget"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  protocol b {
    associatedtype c
    func d -> c
    struct e: b {
      d->some a
      class f<g: f<c> {        h->g { fatalError(
