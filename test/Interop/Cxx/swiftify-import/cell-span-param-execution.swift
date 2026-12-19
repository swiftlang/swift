// REQUIRES: std_span
// REQUIRES: swift_feature_SafeInteropCellSpanParameters
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: swift_feature_Cells
// REQUIRES: executable_test

// UNSUPPORTED: back_deployment_runtime || use_os_stdlib

// RUN: %target-run-simple-swift-split-file(test.swift -I %t%{fs-sep}Inputs -target %target-swift-6.2-abi-triple -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature SafeInteropCellSpanParameters -enable-experimental-feature Cells -enable-experimental-feature Lifetimes)

//--- Inputs/module.modulemap
module CellSpanParam {
  header "cell-span-param.h"
  requires cplusplus
}

//--- Inputs/cell-span-param.h
#pragma once

#include <span>

using IntSpan = std::span<int>;
using ConstIntSpan = std::span<const int>;

inline void increment(int *__attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {
  for (int i = 0; i < n; ++i)
    p[i] += 1;
}

inline int sum(const int *__attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {
  int s = 0;
  for (int i = 0; i < n; ++i)
    s += p[i];
  return s;
}

// `dst` and `src` may alias.
inline void addInto(int *__attribute__((__counted_by__(n))) dst [[clang::noescape]],
                    int *__attribute__((__counted_by__(n))) src [[clang::noescape]], int n) {
  for (int i = 0; i < n; ++i)
    dst[i] += src[i];
}

inline void doubleAll(IntSpan s [[clang::noescape]]) {
  for (int &x : s)
    x *= 2;
}

inline int spanSum(ConstIntSpan s [[clang::noescape]]) {
  int r = 0;
  for (int x : s)
    r += x;
  return r;
}

inline void incrementRestrict(int *__restrict__ __attribute__((__counted_by__(n))) p [[clang::noescape]], int n) {
  for (int i = 0; i < n; ++i)
    p[i] += 1;
}

//--- test.swift
import StdlibUnittest
import CellSpanParam

var suite = TestSuite("CellSpanParam")

suite.test("counted_by") {
  var a: [CInt] = [1, 2, 3, 4]
  do {
    var span = a.mutableSpan
    increment(span.mutableCells())
  }
  expectEqual(a, [2, 3, 4, 5])
  expectEqual(sum(a.span.cells()), 14)
}

suite.test("aliasing counted_by") {
  var a: [CInt] = [1, 2, 3]
  do {
    var span = a.mutableSpan
    let cells = span.mutableCells()
    addInto(cells, cells)
  }
  expectEqual(a, [2, 4, 6])
}

suite.test("std::span") {
  var a: [CInt] = [1, 2, 3]
  do {
    var span = a.mutableSpan
    doubleAll(span.mutableCells())
  }
  expectEqual(a, [2, 4, 6])
  expectEqual(spanSum(a.span.cells()), 12)
}

suite.test("empty") {
  increment(Span<MutableCell<CInt>>())
  expectEqual(sum(Span<Cell<CInt>>()), 0)
  doubleAll(Span<MutableCell<CInt>>())
  expectEqual(spanSum(Span<Cell<CInt>>()), 0)
}

suite.test("restrict") {
  var a: [CInt] = [1, 2]
  do {
    var span = a.mutableSpan
    incrementRestrict(&span)
  }
  expectEqual(a, [2, 3])
}

runAllTests()
