// Dynamic initializers of namespace-scope variables declared in an imported
// C++ header must run before main, even if Swift never names the variable.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// By default, Swift does not emit strongCounted, so lib.o must define it.
// RUN: %target-clangxx -std=c++17 -c %t/lib.cpp -I %t/Inputs -o %t/lib.o
// RUN: %target-build-swift %t/main.swift %t/lib.o -I %t/Inputs -cxx-interoperability-mode=default -o %t/main
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main | %FileCheck %s

// With EmitAllClangModuleInitializers, Swift emits strongCounted itself.
// RUN: %target-build-swift %t/main.swift -I %t/Inputs -cxx-interoperability-mode=default -enable-experimental-feature EmitAllClangModuleInitializers -o %t/main-all
// RUN: %target-codesign %t/main-all
// RUN: %target-run %t/main-all | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_EmitAllClangModuleInitializers

//--- Inputs/module.modulemap
module StaticInit {
  header "static-init.h"
  requires cplusplus
}

module StaticInitDep {
  header "static-init-dep.h"
  requires cplusplus
}

module StaticInitStrong {
  header "static-init-strong.h"
  requires cplusplus
}

module OrderConfig {
  header "order-config.h"
  requires cplusplus
}

module OrderClient {
  header "order-client.h"
  requires cplusplus
}

module OrderLog {
  header "order-log.h"
  requires cplusplus
}

module OrderA {
  header "order-a.h"
  requires cplusplus
}

module OrderB {
  header "order-b.h"
  requires cplusplus
}

//--- Inputs/static-init-dep.h
#pragma once

inline int transitiveInitRan = 0;

struct SetsTransitiveFlagOnInit {
  SetsTransitiveFlagOnInit() { transitiveInitRan = 43; }
};

// In a module that Swift does not import directly.
static SetsTransitiveFlagOnInit unreferencedInDep;

//--- Inputs/static-init.h
#pragma once

#include "static-init-dep.h"

inline int initRan = 0;

struct SetsFlagOnInit {
  SetsFlagOnInit() { initRan = 42; }
};

// Never named from Swift.
static SetsFlagOnInit unreferenced;

inline int inlineInitRan = 0;

struct SetsInlineFlagOnInit {
  SetsInlineFlagOnInit() { inlineInitRan = 44; }
};

// Never named from Swift.
inline SetsInlineFlagOnInit unreferencedInline;

inline int getInitRan() { return initRan; }
inline int getTransitiveInitRan() { return transitiveInitRan; }
inline int getInlineInitRan() { return inlineInitRan; }

struct HasValue {
  int value;
  HasValue() : value(7) {}
};

// Named from Swift.
static HasValue referenced;

//--- Inputs/static-init-strong.h
#pragma once

inline int strongInitCount = 0;

struct CountsInit {
  CountsInit() { ++strongInitCount; }
};

// Strong external definition.
CountsInit strongCounted;

inline int getStrongInitCount() { return strongInitCount; }

//--- lib.cpp
#include "static-init-strong.h"

//--- Inputs/order-config.h
#pragma once

inline int limitsReady = 0;

struct Limits {
  int retries;
  Limits() : retries(3) { limitsReady = 1; }
};

// Internal linkage (namespace-scope const) with a dynamic initializer.
const Limits kLimits;

//--- Inputs/order-client.h
#pragma once

#include "order-config.h"

inline int unreferencedObserved = -1;
inline int referencedObserved = -1;

struct ObservesLimits {
  int seen;
  ObservesLimits(int &out) : seen(limitsReady ? kLimits.retries : 0) {
    out = seen;
  }
};

// Both must be initialized after kLimits, which is included before them.
static ObservesLimits unreferencedPolicy(unreferencedObserved);
static ObservesLimits referencedPolicy(referencedObserved);

inline int getUnreferencedObserved() { return unreferencedObserved; }

//--- Inputs/order-log.h
#pragma once

inline int initOrder = 0;
inline void recordInit(int id) { initOrder = initOrder * 10 + id; }

//--- Inputs/order-a.h
#pragma once

#include "order-log.h"

struct RecordsA {
  RecordsA() { recordInit(1); }
};
static RecordsA recordsA;

//--- Inputs/order-b.h
#pragma once

#include "order-log.h"

struct RecordsB {
  RecordsB() { recordInit(2); }
};
static RecordsB recordsB;

inline int getInitOrder() { return initOrder; }

//--- main.swift
import StaticInit
import StaticInitStrong
import OrderClient
import OrderA
import OrderB

// CHECK: referenced: 7
print("referenced: \(referenced.value)")

// CHECK: unreferenced: 42
print("unreferenced: \(getInitRan())")

// CHECK: transitive: 43
print("transitive: \(getTransitiveInitRan())")

// CHECK: inline: 44
print("inline: \(getInlineInitRan())")

// CHECK: strong: 1
print("strong: \(getStrongInitCount())")

// CHECK: order unreferenced: 3
print("order unreferenced: \(getUnreferencedObserved())")

// CHECK: order referenced: 3
print("order referenced: \(referencedPolicy.seen)")

// CHECK: import order: 12
print("import order: \(getInitOrder())")
