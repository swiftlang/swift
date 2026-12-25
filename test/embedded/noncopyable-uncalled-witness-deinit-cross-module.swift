// Specializing a generic function that calls one requirement of a protocol
// devirtualizes the witness method, which deserializes the conformance's whole
// witness table, including the witnesses of requirements nothing calls. Those
// witnesses must still be optimized: here the uncalled `consuming` witness has
// to destroy `self`, whose generic `@_alwaysEmitIntoClient` deinit must be
// devirtualized and specialized in the client. Otherwise the client is
// rejected with "deinit of non-'Copyable' type 'Buffer<Node>' not visible in
// the current module".

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -c -parse-as-library -O %t/L.swift -module-name L -o %t/L.o -emit-module -emit-module-path %t/L.swiftmodule

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -emit-ir -O -I %t %t/main.swift -module-name main -o /dev/null
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -emit-ir -Onone -I %t %t/main.swift -module-name main -o /dev/null

// It must also build and run end to end:
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -c -O -I %t %t/main.swift -module-name main -o %t/main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/main.o %t/L.o -o %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %t/main.swift

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

//--- L.swift

public struct Buffer<Element: ~Copyable>: ~Copyable {
  @usableFromInline var base: UnsafeMutablePointer<Element>?
  @usableFromInline var count: Int
  public init() { base = nil; count = 0 }

  @_alwaysEmitIntoClient
  deinit {
    print("Buffer.deinit")
    if let base { base.deinitialize(count: count); base.deallocate() }
  }
}

public enum Node: ~Copyable {
  case string(String)
  // Contains itself through the generic container.
  case children(Buffer<Node>)
}

public protocol Handler: ~Copyable {
  consuming func used()
  consuming func unused()
}

public struct Holder: Handler, ~Copyable {
  var node: Node
  public init(node: consuming Node) { self.node = node }
  public consuming func used() { print("used") }
  public consuming func unused() { print("unused") }
}

//--- main.swift

import L

@inline(never)
func generic<H: Handler & ~Copyable>(_ h: consuming H) {
  h.used()
}

// CHECK: used
generic(Holder(node: .string("x")))

// CHECK-NEXT: used
// CHECK-NEXT: Buffer.deinit
generic(Holder(node: .children(Buffer())))
