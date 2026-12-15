// Init accessors across a module boundary, with the library and the client
// built with and without SIL opaque values.
//
// The init accessors are ABI-public (`@usableFromInline`) or emitted into the
// client (`@_alwaysEmitIntoClient`), and they are called from `@inlinable`
// and `@_alwaysEmitIntoClient` initializers, so both bodies and call sites
// cross the module boundary.
//
// Serialized bodies are always in lowered-address form, because
// serialization runs after AddressLowering, so a client sees the same
// bodies whichever mode built the library.

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/plain)
// RUN: %empty-directory(%t/ov)
// RUN: split-file %s %t/src

// Library without opaque values.
// RUN: %target-build-swift %t/src/Library.swift -swift-version 5 -emit-module -emit-library \
// RUN:    -enable-library-evolution -module-name Library \
// RUN:    -o %t/plain/%target-library-name(Library) \
// RUN:    -emit-module-interface-path %t/plain/Library.swiftinterface
// RUN: %target-codesign %t/plain/%target-library-name(Library)

// 1. Client without opaque values.
// RUN: %target-build-swift -I %t/plain -L %t/plain -l Library %t/src/main.swift %target-rpath(%t/plain) -o %t/plain/main.out
// RUN: %target-codesign %t/plain/main.out
// RUN: %target-run %t/plain/main.out %t/plain/%target-library-name(Library) 2>&1 | %FileCheck %t/src/main.swift

// 2. Client with opaque values, at -Onone and -O.
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -I %t/plain -L %t/plain -l Library %t/src/main.swift %target-rpath(%t/plain) -o %t/plain/main-ov.out
// RUN: %target-codesign %t/plain/main-ov.out
// RUN: %target-run %t/plain/main-ov.out %t/plain/%target-library-name(Library) 2>&1 | %FileCheck %t/src/main.swift
// RUN: %target-build-swift -O -Xfrontend -enable-sil-opaque-values -I %t/plain -L %t/plain -l Library %t/src/main.swift %target-rpath(%t/plain) -o %t/plain/main-ov-O.out
// RUN: %target-codesign %t/plain/main-ov-O.out
// RUN: %target-run %t/plain/main-ov-O.out %t/plain/%target-library-name(Library) 2>&1 | %FileCheck %t/src/main.swift

// Library with opaque values.
// RUN: %target-build-swift %t/src/Library.swift -swift-version 5 -emit-module -emit-library \
// RUN:    -Xfrontend -enable-sil-opaque-values \
// RUN:    -enable-library-evolution -module-name Library \
// RUN:    -o %t/ov/%target-library-name(Library) \
// RUN:    -emit-module-interface-path %t/ov/Library.swiftinterface
// RUN: %target-codesign %t/ov/%target-library-name(Library)

// 3. Client without opaque values.
// RUN: %target-build-swift -I %t/ov -L %t/ov -l Library %t/src/main.swift %target-rpath(%t/ov) -o %t/ov/main.out
// RUN: %target-codesign %t/ov/main.out
// RUN: %target-run %t/ov/main.out %t/ov/%target-library-name(Library) 2>&1 | %FileCheck %t/src/main.swift

// 4. Client with opaque values.
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -I %t/ov -L %t/ov -l Library %t/src/main.swift %target-rpath(%t/ov) -o %t/ov/main-ov.out
// RUN: %target-codesign %t/ov/main-ov.out
// RUN: %target-run %t/ov/main-ov.out %t/ov/%target-library-name(Library) 2>&1 | %FileCheck %t/src/main.swift

// 5. Client with opaque values, rebuilding the library's module from its
//    interface.
// RUN: rm %t/ov/Library.swiftmodule
// RUN: %target-build-swift -Xfrontend -enable-sil-opaque-values -I %t/ov -L %t/ov -l Library %t/src/main.swift %target-rpath(%t/ov) -o %t/ov/main-ov-interface.out
// RUN: %target-codesign %t/ov/main-ov-interface.out
// RUN: %target-run %t/ov/main-ov-interface.out %t/ov/%target-library-name(Library) 2>&1 | %FileCheck %t/src/main.swift

// REQUIRES: executable_test
// UNSUPPORTED: remote_run || device_run

//--- Library.swift

// An ABI-public init accessor with one `initializes` and one `accesses`,
// called from an inlinable initializer.
@frozen
public struct Scaled {
  @usableFromInline var scale: Int
  @usableFromInline var _x: Int

  public var x: Int {
    @usableFromInline
    @storageRestrictions(initializes: _x, accesses: scale)
    init {
      _x = newValue * scale
    }
    get { _x / scale }
  }

  @inlinable
  public init(x: Int, scale: Int) {
    self.scale = scale
    self.x = x
  }
}

// Two `initializes`, emitted into the client.
@frozen
public struct Pair {
  @usableFromInline var _a: Int
  @usableFromInline var _b: String

  public var both: (Int, String) {
    @_alwaysEmitIntoClient
    @storageRestrictions(initializes: _a, _b)
    init {
      (_a, _b) = newValue
    }
    get { (_a, _b) }
  }

  @_alwaysEmitIntoClient
  public init(a: Int, b: String) {
    self.both = (a, b)
  }
}

// An address-only `initializes`.
@frozen
public struct Generic<T> {
  @usableFromInline var _value: T

  public var value: T {
    @usableFromInline
    @storageRestrictions(initializes: _value)
    init {
      _value = newValue
    }
    get { _value }
  }

  @inlinable
  public init(value: T) {
    self.value = value
  }
}

// A resilient type, initialized inside the library.
public struct Opaque {
  var _x: String
  public var x: String {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }

  public init(x: String) {
    self.x = x
  }
}

//--- main.swift
import Library

let scaled = Scaled(x: 4, scale: 10)
print("Scaled.x = \(scaled.x)")
// CHECK: Scaled.x = 4

let pair = Pair(a: 1, b: "b")
print("Pair.both = \(pair.both)")
// CHECK: Pair.both = (1, "b")

let generic = Generic(value: "generic")
print("Generic.value = \(generic.value)")
// CHECK: Generic.value = generic

let opaque = Opaque(x: "opaque")
print("Opaque.x = \(opaque.x)")
// CHECK: Opaque.x = opaque
