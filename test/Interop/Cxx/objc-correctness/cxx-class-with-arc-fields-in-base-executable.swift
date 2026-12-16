// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-build-swift %t/main.swift -I %t/Inputs -cxx-interoperability-mode=default -o %t/main
// RUN: %target-codesign %t/main
// RUN: %target-run %t/main | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: objc_interop

// Swift retains and releases the ObjC ARC fields of a base class when it
// copies and destroys a C++ class.

//--- Inputs/module.modulemap
module ARCBase {
  header "header.h"
  requires cplusplus
  export *
}

//--- Inputs/header.h
#import <Foundation/Foundation.h>

struct StrongBase {
  NSObject *_Nullable object;
};

struct DerivesFromStrongBase : StrongBase {
  int value;
};

inline DerivesFromStrongBase makeHolding(NSObject *_Nonnull object) {
  DerivesFromStrongBase d;
  d.object = object;
  d.value = 0;
  return d;
}

// The callee destroys its parameter, which releases d.object.
inline void takeByValue(DerivesFromStrongBase d) {}

//--- main.swift
import ARCBase
import Foundation

class Tracker: NSObject {
  let name: String
  init(_ name: String) {
    self.name = name
    super.init()
  }
  deinit { print("deinit \(name)") }
}

@inline(never)
func dropValue() {
  let d = makeHolding(Tracker("dropped"))
  _ = d.value
}

@inline(never)
func passCopyByValue() {
  let d = makeHolding(Tracker("passed"))
  takeByValue(d)
  print("after takeByValue")
  _ = d.value
}

dropValue()
print("after dropValue")
// CHECK:      deinit dropped
// CHECK-NEXT: after dropValue

passCopyByValue()
// CHECK-NEXT: after takeByValue
// CHECK-NEXT: deinit passed
