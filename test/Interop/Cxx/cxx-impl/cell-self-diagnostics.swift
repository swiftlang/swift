// A `self` that is a `Ref` of a cell is borrowed from the C++ caller: it
// cannot outlive the call.

// RUN: %target-swift-frontend -emit-sil -o /dev/null -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -target %target-swift-6.2-abi-triple \
// RUN:   -I %S/Inputs \
// RUN:   %s

// REQUIRES: swift_feature_CxxImplementation

import CellSelf

var kept: Ref<MutableCell<Rejections>>? = nil
var later: () -> CInt = { 0 }

extension Ref<MutableCell<Rejections>> {
  // expected-error@+3{{lifetime-dependent variable 'self' escapes its scope}}
  // expected-note@+2{{it depends on the lifetime of argument 'self'}}
  @cxx @implementation
  func escapes() {
    kept = self // expected-note{{this use causes the lifetime-dependent value to escape}}
  }

  // An escaping closure.
  // expected-error@+3{{lifetime-dependent variable 'self' escapes its scope}}
  // expected-note@+2{{it depends on the lifetime of argument 'self'}}
  @cxx @implementation
  func captured() {
    later = { value.value.value } // expected-note{{this use causes the lifetime-dependent value to escape}}
  }
}
