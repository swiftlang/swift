// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeForeignFunctionImpl

// RUN: %empty-directory(%t)
// RUN: split-file --leading-lines %s %t

// test.h is verified too, for unexpected diagnostics.
// RUN: %target-verify-safe-ff-impl-diagnostics %t/test.swift -import-bridging-header %t/test.h -verify-additional-file %t/test.h -enable-experimental-feature SafeForeignFunctionImpl

// Checks that safe `@c @implementation` functions are rejected when the C
// function has an unnamed parameter, which SafeFFImpl's C entry point can't
// refer to. Their annotations are ones that SafeFFImpl supports,
// `const int * __counted_by(n) __noescape p` followed by `int n`.
//
// - `cb_int_const_ne_unnamed`: `p` has no name.
// - `cb_int_const_ne_other_unnamed`: an unnamed `int` parameter follows
//   `int n`.

//--- test.swift
@c @implementation
// expected-error@+1{{cannot generate a C entry point for safe-interop '@implementation' of global function 'cb_int_const_ne_unnamed'}}
public func cb_int_const_ne_unnamed(_ p: Span<Cell<CInt>>) {}

@c @implementation
// expected-error@+1{{cannot generate a C entry point for safe-interop '@implementation' of global function 'cb_int_const_ne_other_unnamed'}}
public func cb_int_const_ne_other_unnamed(_ p: Span<Cell<CInt>>, _ x: CInt) {}

//--- test.h
#include <ptrcheck.h>
#include <lifetimebound.h>

void cb_int_const_ne_unnamed(const int * __counted_by(n) __noescape, int n);

void cb_int_const_ne_other_unnamed(const int * __counted_by(n) __noescape p, int n, int);
