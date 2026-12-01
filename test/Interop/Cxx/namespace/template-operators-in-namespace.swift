// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs %t/main.swift \
// RUN:   -cxx-interoperability-mode=default

// A free templated operator declared in a namespace is instantiated while
// deriving the iterator conformance of a class template instantiation from
// the same namespace, and the instantiated operator is usable from Swift.

//--- Inputs/module.modulemap
module Templates {
  header "templates.h"
  requires cplusplus
}

//--- Inputs/templates.h
#pragma once

namespace std {
struct input_iterator_tag {};
} // namespace std

namespace ns {

template <class T>
struct Iter {
  using iterator_category = std::input_iterator_tag;
  using value_type = T;
  T *ptr;
  const T &operator*() const { return *ptr; }
  Iter &operator++() {
    ++ptr;
    return *this;
  }
};
template <class T>
bool operator==(const Iter<T> &lhs, const Iter<T> &rhs) {
  return lhs.ptr == rhs.ptr;
}
using IntIter = Iter<int>;

} // namespace ns

//--- main.swift
import Templates

func requiresInputIterator<T: UnsafeCxxInputIterator>(_: T.Type) {}

func use(_ lhs: ns.IntIter, _ rhs: ns.IntIter) {
  requiresInputIterator(ns.IntIter.self)
  let _: Bool = lhs == rhs
}
