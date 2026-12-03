// C arrays are imported twice, as a tuple and as an InlineArray, and only one
// of the two is visible. The hidden one must never become a symbol, either
// when an underscored struct's members are folded into a public typedef or
// when internal symbols are requested. A hidden projection prints no
// declaration fragments, so it would show up as an empty fragment list.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %empty-directory(%t/legacy)
// RUN: %empty-directory(%t/legacy-internal)
// RUN: %empty-directory(%t/modern)

// RUN: %target-swift-symbolgraph-extract -module-name M -I %t/M -output-dir %t/legacy -pretty-print
// RUN: %FileCheck %s --check-prefix=LEGACY --input-file %t/legacy/M.symbols.json
// RUN: %FileCheck %s --check-prefixes=NO-EMPTY,NO-MODERN --input-file %t/legacy/M.symbols.json

// RUN: %target-swift-symbolgraph-extract -module-name M -I %t/M -output-dir %t/legacy-internal -pretty-print -minimum-access-level internal
// RUN: %FileCheck %s --check-prefix=LEGACY --input-file %t/legacy-internal/M.symbols.json
// RUN: %FileCheck %s --check-prefixes=NO-EMPTY,NO-MODERN --input-file %t/legacy-internal/M.symbols.json

// The extract tool can't turn on the modern mode, so emit the graph while
// building a module on top of the Clang module instead. That path only keeps
// public symbols of the Clang module, so it's only the typedef folding here.
// RUN: %target-swift-frontend -emit-module -module-name M -import-underlying-module -I %t/M %t/M.swift -emit-module-path %t/modern/M.swiftmodule -emit-symbol-graph -emit-symbol-graph-dir %t/modern -symbol-graph-pretty-print -enable-experimental-feature ModernImportedCArraysOnly -target %target-has-inline-array-triple
// RUN: %FileCheck %s --check-prefix=MODERN --input-file %t/modern/M.symbols.json
// RUN: %FileCheck %s --check-prefixes=NO-EMPTY,NO-LEGACY --input-file %t/modern/M.symbols.json

// REQUIRES: swift_feature_ModernImportedCArraysOnly

// The folded and the plain member are both there, with the visible type.
// LEGACY-DAG: "precise": "c:@SA@_ArrayHolder@FI@elems
// LEGACY-DAG: "precise": "c:@S@PlainArrayStruct@FI@elems"
// LEGACY-DAG: "spelling": ": ("

// MODERN-DAG: "precise": "c:@SA@_ArrayHolder@FI@elems
// MODERN-DAG: "precise": "c:@S@PlainArrayStruct@FI@elems"
// MODERN-DAG: "spelling": ": [4 of "

// These runs have no positive checks, so each NOT covers the whole file.
// NO-EMPTY-NOT: "declarationFragments": []
// NO-MODERN-NOT: "spelling": ": [4 of "
// NO-LEGACY-NOT: "spelling": ": ("

//--- M/module.modulemap
module M {
  header "M.h"
  export *
}

//--- M/M.h
typedef struct {
  int elems[4];
} _ArrayHolder;
typedef _ArrayHolder ArrayHolder;

struct PlainArrayStruct {
  int elems[4];
};

//--- M.swift
public func f() {}
