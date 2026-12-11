// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -c -use-clang-function-types \
// RUN:   -cxx-interoperability-mode=default -I %t/Inputs -module-name M \
// RUN:   -primary-file %t/a.swift -primary-file %t/b.swift \
// RUN:   -o %t/a.o -o %t/b.o

// The first primary file's IRGen resolves the constructors' exception
// specifications. The second primary file must see the same Clang types.

//--- Inputs/module.modulemap
module Ctors {
  header "ctors.h"
  requires cplusplus
}

//--- Inputs/ctors.h
struct Defaulted {
  Defaulted() = default;
};

template <class T> struct Dependent {
  Dependent() noexcept(sizeof(T) > 0) {}
};
using DependentInt = Dependent<int>;

//--- a.swift
import Ctors
func a() { _ = Defaulted(); _ = DependentInt() }

//--- b.swift
import Ctors
func b() { _ = Defaulted(); _ = DependentInt() }
