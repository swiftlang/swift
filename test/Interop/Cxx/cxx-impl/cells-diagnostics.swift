// A `Ref` parameter of an implementation is borrowed from the C++ caller: it
// cannot outlive the call.

// RUN: %target-swift-frontend -emit-sil -o /dev/null -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s

// REQUIRES: swift_feature_CxxImplementation

import Cells

var kept: Ref<MutableCell<CInt>>? = nil
var later: () -> CInt = { 0 }

// A reference.
// expected-error@+3{{lifetime-dependent variable 'x' escapes its scope}}
// expected-note@+2{{it depends on the lifetime of argument 'x'}}
@cxx @implementation
func observeGlobal(_ x: Ref<MutableCell<CInt>>) -> CInt {
  kept = x // expected-note{{this use causes the lifetime-dependent value to escape}}
  return 0
}

// A `__single` pointer.
// expected-error@+3{{lifetime-dependent variable 'x' escapes its scope}}
// expected-note@+2{{it depends on the lifetime of argument 'x'}}
@cxx @implementation
func pickSingle(_ x: Ref<MutableCell<CInt>>) -> CInt {
  kept = x // expected-note{{this use causes the lifetime-dependent value to escape}}
  return 0
}

// A `__single` pointer that may be null.
// expected-error@+3{{lifetime-dependent variable 'p' escapes its scope}}
// expected-note@+2{{it depends on the lifetime of argument 'p'}}
@cxx @implementation
func bumpNullableSingle(_ p: Ref<MutableCell<CInt>>?) {
  kept = p // expected-note{{this use causes the lifetime-dependent value to escape}}
}

// An escaping closure.
// expected-error@+3{{lifetime-dependent variable 'x' escapes its scope}}
// expected-note@+2{{it depends on the lifetime of argument 'x'}}
@cxx @implementation
func readGlobal(_ x: Ref<Cell<CInt>>) -> CInt {
  later = { x.value.value } // expected-note{{this use causes the lifetime-dependent value to escape}}
  return 0
}
