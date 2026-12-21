// REQUIRES: swift_feature_Lifetimes

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -plugin-path %swift-plugin-dir -I %t%{fs-sep}Inputs \
// RUN:   -enable-experimental-feature Lifetimes -strict-memory-safety \
// RUN:   -Xcc -Wno-nullability-completeness %t%{fs-sep}test.swift -verify

// A __counted_by parameter annotated with SWIFT_NOESCAPE gets a Span-based safe
// wrapper, like one annotated with __attribute__((noescape)).

//--- Inputs/module.modulemap
module SwiftNoEscape {
  header "test.h"
}

//--- Inputs/test.h
#include <swift/bridging.h>

#define __counted_by(x) __attribute__((__counted_by__(x)))

void clangNoEscape(int len, int * __counted_by(len) p __attribute__((noescape)));
void swiftNoEscape(int len, int * __counted_by(len) p SWIFT_NOESCAPE);
void swiftNoEscapeConst(int len, const int * __counted_by(len) p SWIFT_NOESCAPE);

//--- test.swift
import SwiftNoEscape

@available(macOS 10.14.4, iOS 12.2, watchOS 5.2, tvOS 12.2, visionOS 1.0, *)
@_lifetime(s: copy s)
func callWithSpans(_ s: inout MutableSpan<CInt>, _ c: Span<CInt>) {
  clangNoEscape(&s)
  swiftNoEscape(&s)
  swiftNoEscapeConst(c)
}
