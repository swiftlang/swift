// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -enable-experimental-feature PimplMacro \
// RUN:   -plugin-path %swift-plugin-dir \
// RUN:   -strict-memory-safety \
// RUN:   -verify-ignore-unrelated \
// RUN:   -target %target-swift-5.8-abi-triple \
// RUN:   -module-name Owners \
// RUN:   -I %t \
// RUN:   %t/owners.swift
// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: swift_feature_PimplMacro

// Strict memory safety with C++ owners. Using the properties of an unsafe C++
// reference type is unsafe unless the extension is `@safe`; the static
// functions stay unsafe either way. Implementing a member of a C++ value type
// needs `@unsafe`, and a `const` reference parameter `borrowing`.

//--- module.modulemap
module CxxOwners {
  header "owners.h"
  requires cplusplus
}

//--- owners.h
#pragma once
#include <swift/bridging>

class SWIFT_UNSAFE_REFERENCE Controller {
public:
  void *_Nullable state = nullptr;
};

class SWIFT_UNSAFE_REFERENCE VouchedController {
public:
  void *_Nullable state = nullptr;
};

class SWIFT_PRIVATE_FILEID("Owners/owners.swift") SWIFT_SAFE Person {
public:
  Person();
  Person(const Person &other) { copyStorage(other); }
  ~Person();

private:
  void copyStorage(const Person &other);
  void copyStorageWithoutBorrowing(const Person &other);
  void copyStorageWithoutUnsafe(const Person &other);
  void *_Nullable swiftStorage SWIFT_UNSAFE = nullptr;
};

//--- owners.swift
import CxxOwners

@Pimpl("state")
extension Controller {
  var count: Int = 0
}

func useController(_ controller: Controller) {
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to parameter 'controller' involves unsafe type 'Controller'}}
  controller.count += 1
  _ = unsafe controller.count
}

@safe @Pimpl("state")
extension VouchedController {
  var count: Int = 0
}

func useVouchedController(_ controller: VouchedController) {
  controller.count += 1
  // expected-warning@+2 {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@+1 {{reference to unsafe static method 'destroyPimpl'}}
  VouchedController.destroyPimpl(nil)
}

@Pimpl("swiftStorage", copyable: true)
extension Person {
  var name: String = ""
}

extension Person {
  @cxx @implementation @unsafe
  public mutating func copyStorage(_ other: borrowing Person) {
    unsafe swiftStorage = Self.copyPimpl(other.swiftStorage)
  }

  // expected-error@+2 {{instance method 'copyStorageWithoutBorrowing' cannot implement C++ function 'copyStorageWithoutBorrowing' because parameter 'other' must be 'borrowing' to match a C++ 'const' reference}}
  @cxx @implementation @unsafe
  public mutating func copyStorageWithoutBorrowing(_ other: Person) {
    unsafe swiftStorage = Self.copyPimpl(other.swiftStorage)
  }

  // expected-error@+4 {{instance method 'copyStorageWithoutUnsafe' must be marked '@unsafe' to implement C++ function 'copyStorageWithoutUnsafe'}}
  // expected-note@+3 {{C++ code may violate exclusive access to 'self' during the call}}
  // expected-note@+2 {{C++ callers may modify parameter 'other' through another reference during the call}}
  @cxx @implementation
  public mutating func copyStorageWithoutUnsafe(_ other: borrowing Person) {
    unsafe swiftStorage = Self.copyPimpl(other.swiftStorage)
  }
}
