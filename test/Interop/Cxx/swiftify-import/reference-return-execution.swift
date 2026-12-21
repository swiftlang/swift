// REQUIRES: swift_feature_SafeInteropWrappers
// REQUIRES: swift_feature_Cells
// REQUIRES: executable_test

// UNSUPPORTED: back_deployment_runtime || use_os_stdlib

// RUN: %target-run-simple-swift-split-file(test.swift -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature SafeInteropWrappers -enable-experimental-feature Cells \
// RUN:   -Xcc -Wno-nullability-completeness)

//--- Inputs/module.modulemap
module RefReturn {
  header "ref-return.h"
  requires cplusplus
}

//--- Inputs/ref-return.h
#pragma once

#include <ptrcheck.h>

struct Counter {
  int value = 0;
  int &get() [[clang::lifetimebound]] { return value; }
  const int &cget() const [[clang::lifetimebound]] { return value; }
  void increment() { value += 1; }
  int *__single _Nonnull getSingle() [[clang::lifetimebound]] { return &value; }
  const int *__single cgetOrNull(bool b) const [[clang::lifetimebound]] { return b ? &value : nullptr; }
};

inline int &pick(int &a [[clang::lifetimebound]], int &b) { return a; }
inline const int &constPick(const int &a [[clang::lifetimebound]]) { return a; }
inline int *__single _Nullable pickOrNull(int &a [[clang::lifetimebound]], bool b) { return b ? &a : nullptr; }

//--- test.swift
import StdlibUnittest
import RefReturn

var suite = TestSuite("ReferenceReturn")

// A Ref returned for an inout dependence keeps exclusive access to its source
// while it is alive, so each Ref lives in its own scope.
suite.test("free function") {
  guard #available(SwiftStdlib 6.2, *) else { return }
  var a: CInt = 1
  var b: CInt = 2
  do {
    let r: Ref<MutableCell<CInt>> = pick(&a, &b)
    expectEqual(r.value.value, 1)
    r.value.value = 42
  }
  expectEqual(a, 42)
  expectEqual(b, 2)

  let c: Ref<Cell<CInt>> = constPick(a)
  expectEqual(c.value.value, 42)
}

suite.test("method") {
  guard #available(SwiftStdlib 6.2, *) else { return }
  var counter = Counter()
  do {
    let r: Ref<MutableCell<CInt>> = counter.get()
    r.value.value = 5
    r.value.value += 1
  }
  expectEqual(counter.value, 6)

  let c: Ref<Cell<CInt>> = counter.cget()
  expectEqual(c.value.value, 6)
}

suite.test("nonnull __single pointer") {
  guard #available(SwiftStdlib 6.2, *) else { return }
  var counter = Counter()
  do {
    let r: Ref<MutableCell<CInt>> = counter.getSingle()
    r.value.value = 5
  }
  expectEqual(counter.value, 5)
}

suite.test("nullable __single pointer") {
  guard #available(SwiftStdlib 6.2, *) else { return }
  var a: CInt = 1
  do {
    let r: Ref<MutableCell<CInt>>? = pickOrNull(&a, false)
    expectNil(r)
  }
  do {
    let r: Ref<MutableCell<CInt>>? = pickOrNull(&a, true)
    expectNotNil(r)
    r?.value.value = 42
  }
  expectEqual(a, 42)

  var counter = Counter()
  counter.value = 7
  let none: Ref<Cell<CInt>>? = counter.cgetOrNull(false)
  expectNil(none)
  let some: Ref<Cell<CInt>>? = counter.cgetOrNull(true)
  expectEqual(some?.value.value, 7)
}

runAllTests()
