// RUN: %target-typecheck-verify-swift

// this test verifies what features are still behind the experimental flag by not providing it.

struct SomeValue {}

class NoncopyableClass: ~Copyable {} // expected-error {{classes cannot be '~Copyable'}}

func checkOldConsumeName() {
  let x = SomeValue()

  let _ = _move x // expected-error {{cannot find '_move' in scope}} expected-astgen-note {{insert newline}} expected-astgen-note {{insert ';'}}
  // expected-cparser-error@-1 {{consecutive statements on a line must be separated by ';'}} expected-astgen-error@-1 {{consecutive statements on a line must be separated by newline or ';'}}
  // expected-warning@-2 {{expression of type 'SomeValue' is unused}}
}

// FIXME: Figure out why the borrow operator is complaining about the borrow type
// in the standard library
func checkBorrow() {
  //let x = SomeValue()

  //let _ = _borrow x // expectedFIXME-error {{cannot find '_borrow' in scope}}
  // expectedFIXME-error@-1 {{consecutive statements on a line must be separated by ';'}}
  // expectedFIXME-warning@-2 {{expression of type 'SomeValue' is unused}}
}

func checkNoImplicitCopy1(@_noImplicitCopy x: SomeValue) {}
// expected-error@-1 {{Can not use feature when experimental move only is disabled! Pass the frontend flag -enable-experimental-move-only to swift to enable the usage of this language feature}}

func checkNoImplicitCopy2(_ x: SomeValue) {
  @_noImplicitCopy let y = x
  // expected-error@-1 {{Can not use feature when experimental move only is disabled! Pass the frontend flag -enable-experimental-move-only to swift to enable the usage of this language feature}}
  checkNoImplicitCopy2(y)
}

// coverage to ensure the feature flag is working
#if $MoveOnly
  func guardedFn() {}
#endif

func caller() {
  guardedFn()
}



