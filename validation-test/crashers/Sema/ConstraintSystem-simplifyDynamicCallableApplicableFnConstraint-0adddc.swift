// {"kind":"typecheck","original":"de3e0442","signature":"swift::constraints::ConstraintSystem::simplifyDynamicCallableApplicableFnConstraint(swift::Type, swift::Type, swift::optionset::OptionSet<swift::constraints::ConstraintSystem::TypeMatchFlags, unsigned int>, swift::constraints::ConstraintLocatorBuilder)","signatureAssert":"Assertion failed: ((func2->getParams()[0].getLabel() == ctx.Id_withArguments || func2->getParams()[0].getLabel() == ctx.Id_withKeywordArguments) && \"Expected 'dynamicallyCall' method argument label 'withArguments' \" \"or 'withKeywordArguments'\"), function simplifyDynamicCallableApplicableFnConstraint","signatureNext":"ConstraintSystem::simplifyConstraint"}
// The crash depends on the C++ parser's handling of this input, which ASTGen
// handles differently. Expect it to fail, so that we notice if it crashes again.
// XFAIL: parser_astgen
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  @dynamicCallable protocol b {
      dynamicallyCall(withArguments: [a]) -> Int
  }
  class c: b {
      dynamicallyCall( [a]) -> Int
    class f: c {
        dynamicallyCall(withArguments: [a])
      let d = f(
      let e = d(
