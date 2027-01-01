// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-ir -g %t/test.swift -I %t/Inputs -cxx-interoperability-mode=default -o /dev/null

// IRGen can't yet reconstruct the debug type of a C++ type declared in a
// namespace, so it doesn't try to round-trip types that contain one. That
// includes a SIL function type with pattern substitutions, such as a function
// type that also involves a generic parameter.

//--- Inputs/module.modulemap
module NamespacedEnum {
  header "namespaced-enum.h"
  requires cplusplus
  export *
}

//--- Inputs/namespaced-enum.h
namespace outer {
namespace inner {
enum __attribute__((enum_extensibility(open))) Attribute : unsigned short {
  first = 1
};
enum class Scoped { value };
}
}

//--- test.swift
import NamespacedEnum

class Reader<S> {
  enum Value { case some(S), none }

  func withAppend(
    _ body: ((outer.inner.Attribute, S) -> Void) -> Void
  ) { }

  func withScoped(_ body: (outer.inner.Scoped, Value) -> Void) {
    body(.value, .none)
  }
}

func generic<T>(_ body: (outer.inner.Attribute, T) -> T, _ t: T) -> T {
  body(outer.inner.Attribute(rawValue: 1)!, t)
}
