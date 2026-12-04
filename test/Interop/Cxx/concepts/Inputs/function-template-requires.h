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
// expected-error@+1 {{constraints not satisfied for function template 'constrained' [with T = Unrelated]}}
int constrained(T x) {
  return x.value;
}

// Trailing requires-clause.
template <class T>
// expected-error@+1 {{constraints not satisfied for function template 'trailing' [with T = Unrelated]}}
int trailing(T x)
  requires DerivedFrom<T, Base> // expected-note {{evaluated to false}}
{
  return x.value;
}

// Type constraint on the template parameter.
template <class T>
concept HasBase = DerivedFrom<T, Base>; // expected-note {{evaluated to false}}

template <HasBase T> // expected-note {{does not satisfy 'HasBase'}}
// expected-error@+1 {{constraints not satisfied for function template 'typeConstraint' [with T = Unrelated]}}
int typeConstraint(T x) {
  return x.value;
}

// Constraint that would be ill-formed to substitute is just unsatisfied.
template <class T>
  requires requires { typename T::Nested; } // expected-note {{would be invalid}}
// expected-error@+1 {{constraints not satisfied for function template 'needsNested' [with T = Unrelated]}}
int needsNested(T x) {
  return 0;
}

struct WithNested {
  using Nested = int;
};

// Member function template.
struct Checker {
  template <class T>
    requires DerivedFrom<T, Base> // expected-note {{evaluated to false}}
  // expected-error@+1 {{constraints not satisfied for function template 'check' [with T = Unrelated]}}
  int check(T x) const {
    return x.value;
  }
};

// Member function template whose constraint refers to the enclosing class
// template's parameter.
template <class T>
struct Holder {
  template <class U>
    requires DerivedFrom<U, T> // expected-note {{evaluated to false}}
  // expected-error@+1 {{constraints not satisfied for function template 'get' [with U = Unrelated]}}
  int get(U x) const {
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
// expected-error@+1 {{constraints not satisfied for function template 'constrainedRef' [with T = UnrelatedRef *]}}
int constrainedRef(T x) {
  return x->value;
}
