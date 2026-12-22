// {"kind":"typecheck","original":"de3e0442","signature":"swift::constraints::ConstraintSystem::simplifyDynamicCallableApplicableFnConstraint(swift::Type, swift::Type, swift::optionset::OptionSet<swift::constraints::ConstraintSystem::TypeMatchFlags, unsigned int>, swift::constraints::ConstraintLocatorBuilder)","signatureAssert":"Assertion failed: ((func2->getParams()[0].getLabel() == ctx.Id_withArguments || func2->getParams()[0].getLabel() == ctx.Id_withKeywordArguments) && \"Expected 'dynamicallyCall' method argument label 'withArguments' \" \"or 'withKeywordArguments'\"), function simplifyDynamicCallableApplicableFnConstraint","signatureNext":"ConstraintSystem::simplifyConstraint"}
// RUN: not --crash %target-swift-frontend -typecheck %s
protocol a
  @dynamicCallable protocol b {
      func dynamicallyCall(withArguments: [a]) -> Int
  }
  class c: b {
      func dynamicallyCall( _: [a]) -> Int
    class f: c {
        func dynamicallyCall(withArguments: [a])
      let d = f()
      let e = d()
