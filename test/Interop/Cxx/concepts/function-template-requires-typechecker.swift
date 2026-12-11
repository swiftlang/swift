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

// The errors are reported at the call. The notes in the header point to the
// template and explain which constraint failed.
func violated(_ u: Unrelated, _ ur: UnrelatedRef) {
  let _ = constrained(u) // expected-error {{constraints not satisfied for C++ function template 'constrained' [with T = Unrelated]}}
  let _ = trailing(u) // expected-error {{constraints not satisfied for C++ function template 'trailing' [with T = Unrelated]}}
  let _ = typeConstraint(u) // expected-error {{constraints not satisfied for C++ function template 'typeConstraint' [with T = Unrelated]}}
  let _ = needsNested(u) // expected-error {{constraints not satisfied for C++ function template 'needsNested' [with T = Unrelated]}}
  // These errors spell the member templates with qualified names; the notes in
  // the header identify which template failed.
  let _ = Checker().check(u) // expected-error {{constraints not satisfied for C++ function template}}
  let _ = BaseHolder().get(u) // expected-error {{constraints not satisfied for C++ function template}}
  let _ = constrainedRef(ur) // expected-error {{constraints not satisfied for C++ function template 'constrainedRef' [with T = UnrelatedRef *]}}
}
