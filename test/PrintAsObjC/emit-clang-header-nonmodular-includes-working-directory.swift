// The header printer appends '/' to search paths even with native '\' separators.
// UNSUPPORTED: OS_FAMILY=windows

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: cd %t
// RUN: %target-swift-frontend -typecheck Lib.swift -emit-clang-header-path Lib.h \
// RUN:   -emit-clang-header-nonmodular-includes -Xcc -I. \
// RUN:   -Xcc -fmodule-map-file=maps/module.modulemap -Xcc -working-directory -Xcc .
// RUN: %FileCheck %s < Lib.h
// RUN: %target-clang -fsyntax-only -fno-modules -x c -I. Lib.h

// CHECK: @import Shapes;
// CHECK-NEXT: #elif defined(__OBJC__)
// CHECK-NEXT: #import <headers/Point.h>
// CHECK-NEXT: #else
// CHECK-NEXT: #include <headers/Point.h>
// CHECK-NEXT: #endif

//--- maps/module.modulemap
module Shapes {
  header "../headers/Point.h"
  export *
}

//--- headers/Point.h
typedef struct TestPoint { int x; } TestPoint;

//--- Lib.swift
import Shapes

@c(echoPoint)
public func echoPoint(_ point: TestPoint) -> TestPoint { point }
