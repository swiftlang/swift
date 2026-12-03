// A C++ class with a protected destructor, copy constructor, or move
// constructor can only be used as a base class. Using it as a value is an
// error that says which special member is protected, with a note that points
// to it.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -cxx-interoperability-mode=default \
// RUN:     -I %t%{fs-sep}Inputs %t%{fs-sep}main.swift \
// RUN:     -verify-additional-file %t%{fs-sep}Inputs%{fs-sep}protected.h

//--- Inputs/module.modulemap
module Protected {
  header "protected.h"
  requires cplusplus
}

//--- Inputs/protected.h
#pragma once

struct ProtectedDtor {
  int x = 0;
protected:
  ~ProtectedDtor() = default; // expected-note {{destructor declared protected here}}
};

struct ProtectedCopy {
  ProtectedCopy() = default;
protected:
  ProtectedCopy(const ProtectedCopy &) = default; // expected-note {{copy constructor declared protected here}}
};

struct ProtectedMove {
  ProtectedMove() = default;
protected:
  ProtectedMove(ProtectedMove &&) = default; // expected-note {{move constructor declared protected here}}
};

// The destructor is reported when several special members are protected.
struct ProtectedDtorAndCopy {
  ProtectedDtorAndCopy() = default;
protected:
  ~ProtectedDtorAndCopy() = default; // expected-note {{destructor declared protected here}}
  ProtectedDtorAndCopy(const ProtectedDtorAndCopy &) = default;
};

//--- main.swift
import Protected

func useProtectedDtor() {
  let _ = ProtectedDtor() // expected-error {{because its destructor is protected}}
}

func useProtectedCopy() {
  let _ = ProtectedCopy() // expected-error {{because its copy constructor is protected and it has no public move constructor}}
}

func useProtectedMove() {
  let _ = ProtectedMove() // expected-error {{because its move constructor is protected and it has no public copy constructor}}
}

func useProtectedDtorAndCopy() {
  let _ = ProtectedDtorAndCopy() // expected-error {{because its destructor is protected}}
}
