// C calls `@c @implementation`s with cell parameters, passing aliasing
// pointers, and gets the C result from each.

// RUN: %empty-directory(%t)
// RUN: %target-interop-build-clang \
// RUN:   -c %s \
// RUN:   -I %S/Inputs \
// RUN:   -o %t/cells-execution-main.o
// RUN: %target-build-swift \
// RUN:   -module-name CellsExecutionMain \
// RUN:   -parse-as-library \
// RUN:   -I %S/Inputs \
// RUN:   -Xlinker %t/cells-execution-main.o \
// RUN:   %S/Inputs/cells-execution.swift \
// RUN:   -o %t/cells-execution
// RUN: %target-codesign %t/cells-execution
// RUN: %target-run %t/cells-execution | %FileCheck %s

// REQUIRES: executable_test

#include <stdio.h>

#include "cells.h"

int global = 0;
int *_Nullable bumpTarget = 0;
void bump(void) { ++*bumpTarget; }

int main(void) {
  // Aliasing pointers and storage the body reaches otherwise.

  int o = 0;
  printf("observe(&o, &o): %d\n", observe(&o, &o));
  // CHECK: observe(&o, &o): 2

  int d = 100;
  printf("readTwice(&d, &d): %d\n", readTwice(&d, &d));
  // CHECK-NEXT: readTwice(&d, &d): 299

  printf("observeGlobal(&global): %d\n", observeGlobal(&global));
  // CHECK-NEXT: observeGlobal(&global): 7

  global = 40;
  printf("readGlobal(&global): %d\n", readGlobal(&global));
  // CHECK-NEXT: readGlobal(&global): 41

  int h = 3;
  bumpTarget = &h;
  printf("readAroundCallback(&h): %d\n", readAroundCallback(&h));
  // CHECK-NEXT: readAroundCallback(&h): 1
  printf("writeAroundCallback(&h): %d\n", writeAroundCallback(&h));
  // CHECK-NEXT: writeAroundCallback(&h): 11

  global = 0;
  bumpTarget = &global;
  printf("readAroundCallback(&global): %d\n", readAroundCallback(&global));
  // CHECK-NEXT: readAroundCallback(&global): 1
  printf("writeAroundCallback(&global): %d\n", writeAroundCallback(&global));
  // CHECK-NEXT: writeAroundCallback(&global): 11

  // A struct and a pointer slot.

  struct Point point = {1, 2};
  moveBy(&point, 10, 20);
  printf("moveBy: %d %d\n", point.x, point.y);
  // CHECK-NEXT: moveBy: 11 22

  int a = 1, b = 2;
  int *_Nullable p = &a;
  reseat(&p, &b);
  printf("reseat: %s\n", p == &b ? "points at b" : "unchanged");
  // CHECK-NEXT: reseat: points at b

  // An implementation without a cell.

  int values[3] = {0, 0, 0};
  fill(values, 3, 7);
  printf("fill: %d %d %d\n", values[0], values[1], values[2]);
  // CHECK-NEXT: fill: 7 7 7

  return 0;
}
