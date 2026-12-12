// C++ lifetime annotations on the declarations `@cxx @implementation`
// functions implement.

// RUN: %target-typecheck-verify-swift \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN:   -I %S/Inputs

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_Lifetimes

import Lifetimes


// A lifetimebound `const T &` parameter imports as `borrowing`, so the
// implementation spells it `borrowing` too, and a non-escapable result depends
// on it.

@unsafe @cxx @implementation
@_lifetime(borrow t)
func viewTracked(_ t: borrowing Tracked) -> TrackedView {
  return TrackedView(value: nil)
}

// The duplicate check finds every implementation of a C++ method, even ones
// that only differ from it in the addressability of a `borrowing` parameter,
// which the C++ method would otherwise shadow.

extension TrackedViewFactory {
  // expected-note@+3{{previously implemented here}}
  @unsafe @cxx @implementation
  @_lifetime(borrow t)
  static func view(_ t: borrowing Tracked) -> TrackedView {
    return TrackedView(value: nil)
  }
}

extension TrackedViewFactory {
  // expected-error@+1{{duplicate implementation of imported static method 'view'}}
  @unsafe @cxx(view) @implementation
  @_lifetime(borrow t)
  static func viewAlias(_ t: borrowing Tracked) -> TrackedView {
    return TrackedView(value: nil)
  }
}
