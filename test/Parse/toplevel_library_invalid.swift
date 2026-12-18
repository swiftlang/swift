// RUN: %target-typecheck-verify-swift -parse-as-library

let x = 42
x + x; // expected-error {{expressions are not allowed at the top level}} expected-warning {{result of operator '+' is unused}}
// expected-note@-1 {{top-level code is only allowed in 'main.swift'}}
x + x; // expected-error {{expressions are not allowed at the top level}} expected-warning {{result of operator '+' is unused}}
// Make sure we don't crash on closures at the top level
({ }) // expected-error {{expressions are not allowed at the top level}} expected-error{{function is unused}}
({ 5 }()) // expected-error {{expressions are not allowed at the top level}}
// expected-warning @-1 {{result of call to closure returning 'Int' is unused}}


// expected-cparser-error @+3 {{expected 'in' after for-each pattern}}
// expected-cparser-error @+2 {{expected Sequence expression for for-each loop}} expected-astgen-error@+2 {{statements are not allowed at the top level}}
// expected-cparser-error @+1 {{expected '{' to start the body of for-each loop}} expected-astgen-error@+1 {{expected 'in', expression, and body in 'for' statement}}
for i
