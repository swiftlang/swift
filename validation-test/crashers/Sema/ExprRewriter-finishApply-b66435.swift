// {"extraArgs":["-solver-disable-diagnose-valid-salvage"],"kind":"typecheck","original":"79888377","signature":"(anonymous namespace)::ExprRewriter::finishApply(swift::ApplyExpr*, swift::Type, swift::constraints::ConstraintLocatorBuilder, swift::constraints::ConstraintLocatorBuilder)::$_1::operator()(swift::ApplyExpr*, swift::ConcreteDeclRef, swift::Type) const","signatureAssert":"Assertion failed: (openedInstanceTy->castTo<ExistentialArchetypeType>() ->getExistentialType() ->isEqual(existentialInstanceTy)), function operator()","signatureNext":"ExprRewriter::visitApplyExpr"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck -solver-disable-diagnose-valid-salvage %s
func >(a: Any? ) { func b< c >(c) _openExistential(a do : b
