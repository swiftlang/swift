// {"kind":"typecheck","original":"c1253ac3","signature":"(anonymous namespace)::ExprRewriter::coerceCallArguments(swift::ArgumentList*, swift::AnyFunctionType*, swift::ConcreteDeclRef, swift::ApplyExpr*, swift::constraints::ConstraintLocatorBuilder, llvm::ArrayRef<swift::AppliedPropertyWrapper>)","signatureAssert":"Assertion failed: (solution.argumentMatchingChoices.count(locatorPtr) == 1), function coerceCallArguments","signatureNext":"ExprRewriter::buildKeyPathSubscriptComponent"}
// RUN: not --crash %target-swift-frontend -typecheck %s
@dynamicMemberLookup struct a<b> {
  subscript<c>(dynamicMember d: KeyPath<b, c> & Sendable) -> c
  subscript<c>(dynamicMember d: WritableKeyPath<b, c>) -> c
  let KeyPath = \a<a<[Int]>>[0]
}
