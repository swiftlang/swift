// RUN: %target-typecheck-verify-swift -I %S%{fs-sep}Inputs -verify-additional-file %S%{fs-sep}Inputs%{fs-sep}function-template-requires.h -cxx-interoperability-mode=default -target %target-swift-5.8-abi-triple -Xcc -std=c++20

import FunctionTemplateRequires

func satisfied(_ d: Derived, _ w: WithNested, _ dr: DerivedRef) {
  let _ = constrained(d)
  let _ = trailing(d)
  let _ = typeConstraint(d)
  let _ = needsNested(w)
  let _ = Checker().check(d)
  let _ = BaseHolder().get(d)
  let _ = constrainedRef(dr)
}

// TODO: The errors are reported in the header; we should emit them at the
// call site.
func violated(_ u: Unrelated, _ ur: UnrelatedRef) {
  let _ = constrained(u)
  let _ = trailing(u)
  let _ = typeConstraint(u)
  let _ = needsNested(u)
  let _ = Checker().check(u)
  let _ = BaseHolder().get(u)
  let _ = constrainedRef(ur)
}
