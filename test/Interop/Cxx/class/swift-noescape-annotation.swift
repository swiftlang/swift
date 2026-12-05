// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify %t%{fs-sep}test.swift \
// RUN:   -I %t%{fs-sep}Inputs \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -disable-availability-checking \
// RUN:   -strict-memory-safety \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}noescape.h

// SWIFT_NOESCAPE is imported like [[clang::noescape]], and misplaced uses of it
// are diagnosed.

//--- Inputs/module.modulemap
module NoEscape {
    header "noescape.h"
    requires cplusplus
}

//--- Inputs/noescape.h
#include <swift/bridging.h>

struct SWIFT_VIEW View {
  const int *p;
};

struct Owner {
  int data;
};

// expected-note@+1 {{non-'Escapable' parameter 'v' has no lifetime annotation}}
void takeView(View v);
void takeViewClangNoEscape(View v [[clang::noescape]]);
void takeViewSwiftNoEscape(View v SWIFT_NOESCAPE);

// Written before the parameter name, the annotation applies to the parameter's
// type, which [[clang::noescape]] cannot. It is ignored there.
// expected-warning@+2 {{SWIFT_NOESCAPE is ignored on the type of parameter 'v'; write it after the parameter name instead}}
// expected-note@+1 {{non-'Escapable' parameter 'v' has no lifetime annotation}}
void takeViewSwiftNoEscapeBefore(SWIFT_NOESCAPE View v);
// expected-warning@+2 {{SWIFT_NOESCAPE is ignored on the type of parameter 'v'; write it after the parameter name instead}}
// expected-note@+1 {{non-'Escapable' parameter 'v' has no lifetime annotation}}
void takeViewSwiftNoEscapeInType(View SWIFT_NOESCAPE v);
// An unnamed parameter has no position for a declaration attribute.
// expected-warning@+2 {{SWIFT_NOESCAPE is ignored on the type of parameter #1; write it after the parameter name instead}}
// expected-note@+1 {{this takes a non-'Escapable' parameter with no lifetime annotation}}
void takeUnnamedView(View SWIFT_NOESCAPE);

// Like [[clang::noescape]], SWIFT_NOESCAPE is ignored on a parameter that is
// neither a pointer, a reference, nor a record.
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'x'; it only applies to a pointer, reference, class, struct, or union ('int' is invalid)}}
void takeInt(int x SWIFT_NOESCAPE);

// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on function 'freeFunction'; annotate its parameters instead}}
void freeFunction(const Owner &o) SWIFT_NOESCAPE;

// expected-warning@+1 {{SWIFT_NOESCAPE on parameter 'o' contradicts 'lifetimebound', which lets it escape}}
View viewOf(const Owner &o [[clang::lifetimebound]] SWIFT_NOESCAPE);

// expected-warning@+1 {{SWIFT_NOESCAPE on parameter 'o' contradicts 'lifetime_capture_by', which lets it escape}}
void captureInto(const Owner &o [[clang::lifetime_capture_by(out)]] SWIFT_NOESCAPE, View &out);

// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'Record'; it only applies to function parameters and non-static C++ member functions}}
struct SWIFT_NOESCAPE Record {
  int data;
};

struct Methods {
  int data;

  Methods();
  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on constructor 'Methods'; annotate its parameters instead}}
  Methods(int) SWIFT_NOESCAPE;
  Methods(View v SWIFT_NOESCAPE);

  void noEscapeThis() const SWIFT_NOESCAPE;
  void noEscapeParam(View v SWIFT_NOESCAPE) const;
  // expected-note@+1 {{non-'Escapable' parameter 'v' has no lifetime annotation}}
  void escapingParam(View v) const;

  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on static member function 'staticMethod'; annotate its parameters instead}}
  static void staticMethod() SWIFT_NOESCAPE;

  // expected-warning@+1 {{SWIFT_NOESCAPE on 'this' contradicts 'lifetimebound', which lets it escape}}
  View view() const [[clang::lifetimebound]] SWIFT_NOESCAPE;
};

struct SWIFT_VIEW Sink {
  const int *p;
  // Being the target of a capture does not let 'this' escape.
  void capture(const Owner &o [[clang::lifetime_capture_by_this]]) SWIFT_NOESCAPE;
};

// A template is diagnosed once, not once per instantiation.
template <class T>
struct Box {
  T value;
  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on static member function 'make'; annotate its parameters instead}}
  static void make() SWIFT_NOESCAPE;
  // expected-warning@+1 {{SWIFT_NOESCAPE on parameter 'o' contradicts 'lifetimebound', which lets it escape}}
  View viewOf(const Owner &o [[clang::lifetimebound]] SWIFT_NOESCAPE) const;
};
using IntBox = Box<int>;
using FloatBox = Box<float>;

// expected-warning@+2 {{SWIFT_NOESCAPE is ignored on 'Tagged'; it only applies to function parameters and non-static C++ member functions}}
template <class T>
struct SWIFT_NOESCAPE Tagged {
  T value;
};
using TaggedInt = Tagged<int>;
using TaggedFloat = Tagged<float>;

//--- test.swift
import NoEscape

func noEscapeParams(_ v: View, _ o: Owner) {
  takeView(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeView'}}
  takeViewClangNoEscape(v)
  takeViewSwiftNoEscape(v)
  takeViewSwiftNoEscapeBefore(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeViewSwiftNoEscapeBefore'}}
  takeViewSwiftNoEscapeInType(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeViewSwiftNoEscapeInType'}}
  takeUnnamedView(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeUnnamedView'}}
  takeInt(42)
  freeFunction(o)
  _ = viewOf(o)
  var out = v
  captureInto(o, &out)
  _ = Record()
}

func templates(_ o: Owner) {
  IntBox.make()
  FloatBox.make()
  _ = IntBox().viewOf(o)
  _ = FloatBox().viewOf(o)
  _ = TaggedInt()
  _ = TaggedFloat()
}

func noEscapeMethods(_ v: View, _ o: Owner, _ s: Sink) {
  let m = Methods()
  _ = Methods(42)
  _ = Methods(v)
  m.noEscapeThis()
  m.noEscapeParam(v)
  m.escapingParam(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe instance method 'escapingParam'}}
  Methods.staticMethod()
  _ = m.view()
  var sink = s
  sink.capture(o)
}
