// RUN: %target-typecheck-verify-swift

func noConditionNoElse() {
  guard {} // expected-error {{missing condition in 'guard' statement}} expected-cparser-error {{expected 'else' after 'guard' condition}} expected-astgen-error {{expected 'else' in 'guard' statement}}
}
func noCondition() {
  guard else {} // expected-cparser-error {{missing condition in 'guard' statement}} expected-astgen-error {{expected condition in 'guard' statement}} 
}
