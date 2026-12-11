#pragma once

// Constraints on function templates are checked when Swift instantiates them,
// just as clang checks them during template argument deduction.

struct Base {
  int value = 42;
};
struct Derived : Base {};
struct Unrelated {
  int value = 7;
};

template <class T, class U>
concept DerivedFrom = __is_base_of(U, T); // expected-note * {{evaluated to false}}

// requires-clause in the template head.
template <class T>
  requires DerivedFrom<T, Base> // expected-note {{evaluated to false}}
int constrained(T x) { // expected-note {{C++ function template 'constrained' declared here}}
  return x.value;
}

// Trailing requires-clause.
template <class T>
int trailing(T x) // expected-note {{C++ function template 'trailing' declared here}}
  requires DerivedFrom<T, Base> // expected-note {{evaluated to false}}
{
  return x.value;
}

// Type constraint on the template parameter.
template <class T>
concept HasBase = DerivedFrom<T, Base>; // expected-note {{evaluated to false}}

template <HasBase T> // expected-note {{does not satisfy 'HasBase'}}
int typeConstraint(T x) { // expected-note {{C++ function template 'typeConstraint' declared here}}
  return x.value;
}

// Constraint that would be ill-formed to substitute is just unsatisfied.
template <class T>
  requires requires { typename T::Nested; } // expected-note {{would be invalid}}
int needsNested(T x) { // expected-note {{C++ function template 'needsNested' declared here}}
  return 0;
}

struct WithNested {
  using Nested = int;
};

// Member function template.
struct Checker {
  template <class T>
    requires DerivedFrom<T, Base> // expected-note {{evaluated to false}}
  int check(T x) const { // expected-note {{C++ function template 'check' declared here}}
    return x.value;
  }
};

// Member function template whose constraint refers to the enclosing class
// template's parameter.
template <class T>
struct Holder {
  template <class U>
    requires DerivedFrom<U, T> // expected-note {{evaluated to false}}
  int get(U x) const { // expected-note {{C++ function template 'get' declared here}}
    return x.value;
  }
};
using BaseHolder = Holder<Base>;

// Foreign reference types are passed as pointers, so T is deduced as a pointer.
template <class T>
struct RemovePointer {
  using type = T;
};
template <class T>
struct RemovePointer<T *> {
  using type = T;
};

#define IMMORTAL_REF                                                           \
  __attribute__((swift_attr("import_reference")))                              \
  __attribute__((swift_attr("retain:immortal")))                               \
  __attribute__((swift_attr("release:immortal")))

struct IMMORTAL_REF BaseRef {
  int value = 42;
};
struct IMMORTAL_REF DerivedRef : BaseRef {};
struct IMMORTAL_REF UnrelatedRef {
  int value = 7;
};

template <class T>
  requires DerivedFrom<typename RemovePointer<T>::type, BaseRef> // expected-note {{evaluated to false}}
int constrainedRef(T x) { // expected-note {{C++ function template 'constrainedRef' declared here}}
  return x->value;
}
