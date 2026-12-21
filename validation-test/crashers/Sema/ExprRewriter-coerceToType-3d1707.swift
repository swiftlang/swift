// {"kind":"typecheck","signature":"(anonymous namespace)::ExprRewriter::coerceToType(swift::Expr*, swift::Type, swift::constraints::ConstraintLocatorBuilder)","signatureAssert":"Assertion failed: (found && \"No opaque type archetype?\"), function coerceToType","signatureNext":"ExprWalker::rewriteTarget"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  protocol b {
    associatedtype c
    func d -> c
    struct e: b {
      func d()->some a
      class f<g: f<c> {        func h()->g { fatalError()
