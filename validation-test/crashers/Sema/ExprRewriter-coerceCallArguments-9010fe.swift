// {"kind":"typecheck","original":"1c912312","signature":"(anonymous namespace)::ExprRewriter::coerceCallArguments(swift::ArgumentList*, swift::AnyFunctionType*, swift::ConcreteDeclRef, swift::ApplyExpr*, swift::constraints::ConstraintLocatorBuilder, llvm::ArrayRef<swift::AppliedPropertyWrapper>)","signatureAssert":"Assertion failed: (!param.isInOut()), function coerceCallArguments","signatureNext":"ExprRewriter::finishApply"}
// The C++ parser applies a misplaced pre-name 'inout' outside the variadic 'T...', which no
// valid spelling produces; ASTGen puts it inside, as for 'inout T...', and Sema rejects that.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
func a(  inout UnsafeMutableRawPointer...)
a(
