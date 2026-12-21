// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -cxx-interoperability-mode=default -Xcc -std=c++23 -I %t%{fs-sep}Inputs %t%{fs-sep}main.swift

// The importer synthesizes C++ functions that forward their parameters to a
// C++ constructor or method, such as static factories for foreign reference
// type constructors and instance thunks for static operator(). Rvalue reference
// parameters are forwarded with a static_cast, which requires the parameter
// type to be complete. If the type is a class template specialization nothing
// has instantiated yet, Clang instantiates it at the cast's location, which
// must be valid.
//
// Each case uses its own Box<PayloadN> and refers to the synthesized function
// without spelling its parameter types, so nothing else instantiates them first.

//--- Inputs/module.modulemap
module ForwardingTemplateParam {
  header "forwarding-template-param.h"
  requires cplusplus
}

//--- Inputs/forwarding-template-param.h
#pragma once

template <typename T>
struct Box {
  T value;
};

struct Payload1 {};
struct Payload2 {};
struct Payload3 {};

#define FRT                                                                    \
  __attribute__((swift_attr("import_reference")))                              \
  __attribute__((swift_attr("retain:.retain")))                                \
  __attribute__((swift_attr("release:.release")))

#define RETURNS_RETAINED __attribute__((swift_attr("returns_retained")))

struct FRT TakesRValueRefBox {
  mutable int refs = 1;
  void retain() const { ++refs; }
  void release() const { if (--refs == 0) delete this; }

  RETURNS_RETAINED TakesRValueRefBox(Box<Payload1> &&box) {}
};

struct FRT TakesRValueRefBoxWithDefaultArg {
  mutable int refs = 1;
  void retain() const { ++refs; }
  void release() const { if (--refs == 0) delete this; }

  RETURNS_RETAINED TakesRValueRefBoxWithDefaultArg(Box<Payload2> &&box,
                                                   int x = 0) {}
};

struct StaticCallTakesRValueRefBox {
  static void operator()(Box<Payload3> &&box) {}
};

//--- main.swift
import ForwardingTemplateParam

// Factories are synthesized when an initializer is looked up.
@available(SwiftStdlib 5.8, *)
func ctor() {
  let _ = TakesRValueRefBox.init(consuming:)
}

@available(SwiftStdlib 5.8, *)
func ctorDefaultArg() {
  let _ = TakesRValueRefBoxWithDefaultArg.init(consuming:_:)
}

// The instance thunk for static operator() is synthesized before the operator
// itself is imported.
func staticCallOperator(_ x: StaticCallTakesRValueRefBox) {
  let _ = x.callAsFunction
}
