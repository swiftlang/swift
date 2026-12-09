// RUN: rm -rf %t
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify %t%{fs-sep}test.swift \
// RUN:   -I %t%{fs-sep}Inputs \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -disable-availability-checking \
// RUN:   -strict-memory-safety \
// RUN:   -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}noescape.h

// SWIFT_NOESCAPE is imported like [[clang::noescape]], and misplaced uses of it
// are diagnosed. C++ references and 'this' are already treated as
// non-escaping, so it is ignored on them.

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
// Combining it with [[clang::noescape]] is redundant but harmless.
void takeViewBothNoEscape(View v [[clang::noescape]] SWIFT_NOESCAPE);
void takeViewBothGNUNoEscape(__attribute__((noescape)) View v SWIFT_NOESCAPE);
// An array parameter decays to a pointer, so the annotation applies.
void takeArraySwiftNoEscape(const int a[] SWIFT_NOESCAPE);
void takeSizedArraySwiftNoEscape(const int a[4] SWIFT_NOESCAPE);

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
// neither a pointer nor a record.
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'x'; it only applies to a pointer, class, struct, or union ('int' is invalid)}}
void takeInt(int x SWIFT_NOESCAPE);

// A reference needs no annotation to be non-escaping.
void takeViewRef(const View &v);
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'v'; C++ references are already treated as non-escaping}}
void takeViewRefSwiftNoEscape(const View &v SWIFT_NOESCAPE);
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'v'; C++ references are already treated as non-escaping}}
void takeViewRValueRefSwiftNoEscape(View &&v SWIFT_NOESCAPE);
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'p'; C++ references are already treated as non-escaping}}
void takePointerRefSwiftNoEscape(const int *&p SWIFT_NOESCAPE);
using ViewRef = const View &;
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'v'; C++ references are already treated as non-escaping}}
void takeViewRefAliasSwiftNoEscape(ViewRef v SWIFT_NOESCAPE);

// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'freeFunction'; it only applies to function parameters}}
void freeFunction(const Owner &o) SWIFT_NOESCAPE;

// expected-warning@+1 {{SWIFT_NOESCAPE on parameter 'v' contradicts 'lifetimebound', which lets it escape}}
View viewOf(View v [[clang::lifetimebound]] SWIFT_NOESCAPE);

// expected-warning@+1 {{SWIFT_NOESCAPE on parameter 'v' contradicts 'lifetime_capture_by', which lets it escape}}
void captureInto(View v [[clang::lifetime_capture_by(out)]] SWIFT_NOESCAPE, View &out);

// The annotation is ignored on a reference, so it does not contradict a
// lifetime annotation there.
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'o'; C++ references are already treated as non-escaping}}
View viewOfRef(const Owner &o [[clang::lifetimebound]] SWIFT_NOESCAPE);

// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'Record'; it only applies to function parameters}}
struct SWIFT_NOESCAPE Record {
  int data;
};

struct Methods {
  int data;

  Methods();
  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'Methods'; it only applies to function parameters}}
  Methods(int) SWIFT_NOESCAPE;
  Methods(View v SWIFT_NOESCAPE);

  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'noEscapeThis'; it only applies to function parameters, and 'this' is already treated as non-escaping}}
  void noEscapeThis() const SWIFT_NOESCAPE;
  void noEscapeParam(View v SWIFT_NOESCAPE) const;
  // expected-note@+1 {{non-'Escapable' parameter 'v' has no lifetime annotation}}
  void escapingParam(View v) const;

  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'staticMethod'; it only applies to function parameters}}
  static void staticMethod() SWIFT_NOESCAPE;

  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'view'; it only applies to function parameters, and 'this' is already treated as non-escaping}}
  View view() const [[clang::lifetimebound]] SWIFT_NOESCAPE;
};

struct SWIFT_VIEW Sink {
  const int *p;
  // A non-Escapable 'this' needs no annotation to be non-escaping.
  void use() const;
};

// A template is diagnosed once, not once per instantiation.
template <class T>
struct Box {
  T value;
  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'make'; it only applies to function parameters}}
  static void make() SWIFT_NOESCAPE;
  // expected-warning@+1 {{SWIFT_NOESCAPE on parameter 'v' contradicts 'lifetimebound', which lets it escape}}
  View viewOf(View v [[clang::lifetimebound]] SWIFT_NOESCAPE) const;
  void take(View v SWIFT_NOESCAPE) const;
  // A dependent type is not diagnosed in the template.
  void takeDependent(T v SWIFT_NOESCAPE) const;
  // expected-warning@+1 {{SWIFT_NOESCAPE is ignored on parameter 'v'; C++ references are already treated as non-escaping}}
  void takeDependentRef(const T &v SWIFT_NOESCAPE) const;
};
using IntBox = Box<int>;
using FloatBox = Box<float>;
using ViewBox = Box<View>;

template <class T>
// expected-warning@+1 {{SWIFT_NOESCAPE is ignored on 'templateFunction'; it only applies to function parameters}}
void templateFunction(T x, View v SWIFT_NOESCAPE) SWIFT_NOESCAPE;

// expected-warning@+2 {{SWIFT_NOESCAPE is ignored on 'Tagged'; it only applies to function parameters}}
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
  takeViewBothNoEscape(v)
  takeViewBothGNUNoEscape(v)
  takeViewSwiftNoEscapeBefore(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeViewSwiftNoEscapeBefore'}}
  takeViewSwiftNoEscapeInType(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeViewSwiftNoEscapeInType'}}
  takeUnnamedView(v) // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1 {{reference to unsafe global function 'takeUnnamedView'}}
  takeInt(42)
  takeViewRef(v)
  takeViewRefSwiftNoEscape(v)
  takeViewRValueRefSwiftNoEscape(consuming: v)
  takeViewRefAliasSwiftNoEscape(v)
  freeFunction(o)
  _ = viewOf(v)
  var out = v
  captureInto(v, &out)
  _ = viewOfRef(o)
  _ = Record()
}

func pointerRef(_ p: inout UnsafePointer<CInt>?) {
  unsafe takePointerRefSwiftNoEscape(&p)
  unsafe takeArraySwiftNoEscape(p)
  unsafe takeSizedArraySwiftNoEscape(p)
}

func templates(_ v: View, _ b: ViewBox) {
  IntBox.make()
  FloatBox.make()
  _ = IntBox().viewOf(v)
  _ = FloatBox().viewOf(v)
  IntBox().take(v)
  FloatBox().take(v)
  b.takeDependent(v)
  IntBox().takeDependentRef(1)
  FloatBox().takeDependentRef(1)
  templateFunction(1 as CInt, v)
  templateFunction(1 as CFloat, v)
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
  s.use()
}
