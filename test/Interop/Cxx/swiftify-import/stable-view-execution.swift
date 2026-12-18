// REQUIRES: std_span
// REQUIRES: swift_feature_Cells
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: executable_test

// UNSUPPORTED: back_deployment_runtime || use_os_stdlib

// RUN: %target-run-simple-swift-split-file(test.swift -I %t%{fs-sep}Inputs -cxx-interoperability-mode=default -Xcc -std=c++20 \
// RUN:   -enable-experimental-feature Cells -enable-experimental-feature Lifetimes)

//--- Inputs/module.modulemap
module StableView {
  header "stable-view.h"
  requires cplusplus
}

//--- Inputs/stable-view.h
#pragma once

#include <span>
#include <swift/bridging>

using IntSpan = std::span<int>;

struct Buffer;
void retainBuffer(Buffer *b);
void releaseBuffer(Buffer *b);

inline int liveBuffers = 0;

struct SWIFT_SHARED_REFERENCE(retainBuffer, releaseBuffer) Buffer {
  int refCount = 1;
  int data[4] = {1, 2, 3, 4};
  Buffer() { ++liveBuffers; }
  ~Buffer() { --liveBuffers; }
  IntSpan view() [[clang::lifetimebound]] SWIFT_STABLE_VIEW {
    return IntSpan(data, 4);
  }
  int &first() [[clang::lifetimebound]] SWIFT_STABLE_VIEW { return data[0]; }
  int sum() const { return data[0] + data[1] + data[2] + data[3]; }
};

inline void retainBuffer(Buffer *b) { ++b->refCount; }
inline void releaseBuffer(Buffer *b) {
  if (--b->refCount == 0)
    delete b;
}

inline Buffer *makeBuffer() SWIFT_RETURNS_RETAINED {
  return new Buffer();
}

inline IntSpan viewOf(Buffer *b [[clang::lifetimebound]]) SWIFT_STABLE_VIEW {
  return b->view();
}

//--- test.swift
import StdlibUnittest
import StableView

var suite = TestSuite("StableView")

// Foreign reference types are available from Swift 5.8.
if #available(SwiftStdlib 5.8, *) {
  suite.test("method") {
    let b = makeBuffer()!
    let s: Span<MutableCell<CInt>> = b.view()
    expectEqual(s.count, 4)
    s[0].value = 10
    s[3].value += 1
    expectEqual(b.sum(), 10 + 2 + 3 + 5)
    // Writes through a span of an alias are visible through the first span.
    let alias = b
    let t: Span<MutableCell<CInt>> = alias.view()
    t[1].value = 20
    expectEqual(s[1].value, 20)
  }

  // The instance is alive while its views are used, and freed afterwards.
  suite.test("lifetime") {
    do {
      let s: Span<MutableCell<CInt>> = makeBuffer()!.view()
      s[0].value = 50
      expectEqual(liveBuffers, 1)
      expectEqual(s[0].value, 50)
    }
    expectEqual(liveBuffers, 0)
  }

  suite.test("parameter") {
    let b = makeBuffer()!
    let s: Span<MutableCell<CInt>> = viewOf(b)
    s[2].value = 30
    expectEqual(b.sum(), 1 + 2 + 30 + 4)
  }
}

if #available(SwiftStdlib 6.2, *) {
  suite.test("reference") {
    let b = makeBuffer()!
    let r: Ref<MutableCell<CInt>> = b.first()
    r.value.value = 40
    expectEqual(b.sum(), 40 + 2 + 3 + 4)
  }
}

runAllTests()
