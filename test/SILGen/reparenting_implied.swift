// RUN: %target-swift-emit-silgen -enable-library-evolution -module-name A -enable-experimental-feature Reparenting %s | %FileCheck %s
// RUN: %target-swift-emit-silgen -module-name A -enable-experimental-feature Reparenting %s | %FileCheck %s --check-prefix=CONCRETE
// RUN: %target-swift-frontend -emit-ir -enable-library-evolution -module-name A -enable-experimental-feature Reparenting %s -o /dev/null
// RUN: %target-swift-frontend -emit-ir -module-name A -enable-experimental-feature Reparenting %s -o /dev/null

// REQUIRES: swift_feature_Reparenting

// Reparenting 'Legacy' onto 'Consuming' implies a reparented conformance of
// 'Legacy' to 'Consuming's reparentable parent 'Elements', which provides the
// base protocol witness table of the 'Legacy: Consuming' witness table.

@reparentable
public protocol Elements: ~Copyable {
  associatedtype Element: ~Copyable
}

@reparentable
public protocol Consuming: Elements, ~Copyable {
  @_nonoverride associatedtype Element: ~Copyable
  init(consuming: consuming Self.Element)
}

public protocol Legacy: Consuming {
  @_nonoverride associatedtype Element: Copyable
  init(legacy: Element)
}

extension Legacy: @reparented Consuming { }

extension Consuming where Self: Legacy {
  public init(consuming e: consuming Element) { self.init(legacy: e) }
}

public struct S: Legacy {
  public init(legacy: Int) {}
}

// CHECK-LABEL: sil_witness_table shared <Self where Self : Legacy> τ_0_0: Consuming module A {
// CHECK-NEXT:    base_protocol Elements: <Self where Self : Legacy> Self: Elements module A
// CHECK-NEXT:    associated_type Element: Self.Element
// CHECK:         conditional_conformance (Self: Legacy): dependent Self
// CHECK-NEXT:  }

// CHECK-LABEL: sil_witness_table shared <Self where Self : Legacy> τ_0_0: Elements module A {
// CHECK-NEXT:    associated_type Element: Self.Element
// CHECK-NEXT:    conditional_conformance (Self: Legacy): dependent Self
// CHECK-NEXT:  }

// CHECK-LABEL: sil_default_witness_table Legacy {
// CHECK-NEXT:    base_protocol Consuming: <Self where Self : Legacy> Self: Consuming module A
// CHECK-NOT:     base_protocol Elements
// CHECK:       }

// Concrete conformances still get their own base protocol witness tables.
// CONCRETE-LABEL: sil_witness_table [serialized] S: Consuming module A {
// CONCRETE-NEXT:    base_protocol Elements: S: Elements module A
