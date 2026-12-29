// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend %S/swift-existential-type-in-cxx.swift -module-name Core -clang-header-expose-decls=all-public -typecheck -verify -emit-clang-header-path %t/core.h -enable-experimental-feature CxxExistentialInterop
// RUN: %target-interop-build-clangxx -std=c++17 -fsyntax-only -Wno-invalid-offsetof %s -I %t
// RUN: not %target-interop-build-clangxx -std=c++17 -fsyntax-only -Wno-invalid-offsetof %s -I %t -DTEST_NONCOPYABLE_CLASS 2>&1 | %FileCheck -check-prefix=NONCOPYABLE %s

// REQUIRES: swift_feature_CxxExistentialInterop

// The templates only need tags with a WitnessTable typedef, so this can
// check the container layout before generated protocol wrappers exist.

#include "core.h"

using namespace swift::_impl;

struct First {
  struct WitnessTable {};
};
struct Second {
  struct WitnessTable {};
};
struct Marker {
  static constexpr bool IsMarker = true;
};

struct OpaqueLayout : SwiftExistentialType<First, Second> {
  using SwiftExistentialType<First, Second>::_buffer;
  using SwiftExistentialType<First, Second>::_type;
  using WitnessTableStorage<2>::_witnessTables;
};

struct ClassLayout : SwiftClassExistentialType<First, Second> {
  using SwiftClassPayload::_value;
  using WitnessTableStorage<2>::_witnessTables;
};

static_assert(sizeof(SwiftExistentialType<First>) == 5 * sizeof(void *));
static_assert(sizeof(SwiftExistentialType<First, Second>) ==
              6 * sizeof(void *));
static_assert(sizeof(SwiftExistentialType<First, Marker>) ==
              5 * sizeof(void *));
static_assert(sizeof(SwiftExistentialType<First, NonCopyable>) ==
              5 * sizeof(void *));
static_assert(__builtin_offsetof(OpaqueLayout, _buffer) == 0);
static_assert(__builtin_offsetof(OpaqueLayout, _type) == 3 * sizeof(void *));
static_assert(__builtin_offsetof(OpaqueLayout, _witnessTables) ==
              4 * sizeof(void *));

static_assert(sizeof(SwiftClassExistentialType<First>) == 2 * sizeof(void *));
static_assert(sizeof(SwiftClassExistentialType<First, Second>) ==
              3 * sizeof(void *));
static_assert(sizeof(SwiftClassExistentialType<First, Marker>) ==
              2 * sizeof(void *));
static_assert(__builtin_offsetof(ClassLayout, _value) == 0);
static_assert(__builtin_offsetof(ClassLayout, _witnessTables) ==
              sizeof(void *));

// Instantiate both conversions, including the generated opaque operations
// they depend on.
swift::Any convertOpaque(SwiftExistentialType<First> &value) {
  return value;
}

swift::Any convertClass(SwiftClassExistentialType<First> &value) {
  return value;
}

void assignOpaque(SwiftExistentialType<First> &destination,
                  SwiftExistentialType<First> &source) {
  destination = source;
  destination = static_cast<SwiftExistentialType<First> &&>(source);
}

void assignClass(SwiftClassExistentialType<First> &destination,
                 SwiftClassExistentialType<First> &source) {
  destination = source;
  destination = static_cast<SwiftClassExistentialType<First> &&>(source);
}

#ifdef TEST_NONCOPYABLE_CLASS
using InvalidClass = SwiftClassExistentialType<First, NonCopyable>;
static_assert(sizeof(InvalidClass) > 0);
// NONCOPYABLE: SwiftClassExistentialType does not support NonCopyable
#endif
