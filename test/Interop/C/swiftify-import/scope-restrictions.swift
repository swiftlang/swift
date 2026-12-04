// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_SafeInteropWrappers
// REQUIRES: swift_feature_ScopeRestrictions

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature ScopeRestrictions -strict-memory-safety -Xcc -Wno-nullability-completeness %t/test.swift -verify -eager-macro-checking

// Safe interop wrappers are expanded in the module they're imported from, so
// they keep their lifetime dependencies in a module that uses scopes.

//--- test.h
#pragma once

#define __counted_by(x) __attribute__((__counted_by__(x)))
#define __lifetimebound __attribute__((lifetimebound))

int * __counted_by(len) simple(int len, int len2, int * p __counted_by(len2) __lifetimebound);

//--- module.modulemap
module Test {
  header "test.h"
}

//--- test.swift
import Test

func callWrapper(_ p: inout MutableSpan<CInt>) {
  _ = simple(0, &p)
}
