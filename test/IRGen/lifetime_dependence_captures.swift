// RUN: %target-swift-frontend -module-name A -emit-ir -primary-file %s \
// RUN:   -enable-experimental-feature Lifetimes \
// RUN: | %FileCheck %s

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: PTRSIZE=64

// An indirect parameter that the result or another parameter has a scoped
// lifetime dependence on must not be 'captures(none)': the callee may return
// a value that holds the parameter's address (#94606).

public struct NE: ~Escapable {
  @_lifetime(immortal)
  public init() {}
}

public struct AddressOnly {
  var p: any Equatable
}

// CHECK-LABEL: declare{{.*}} swiftcc void @scopedInout(ptr noalias align 8 dereferenceable(8))
@_silgen_name("scopedInout")
@_lifetime(&x)
func scopedInout(_ x: inout Int) -> NE

// CHECK-LABEL: declare{{.*}} swiftcc void @scopedBorrowIndirect(ptr noalias align 8 dereferenceable(40))
@_silgen_name("scopedBorrowIndirect")
@_lifetime(borrow x)
func scopedBorrowIndirect(_ x: borrowing AddressOnly) -> NE

// CHECK-LABEL: declare{{.*}} swiftcc void @scopedToParam(ptr noalias captures(none), ptr noalias align 8 dereferenceable(8))
@_silgen_name("scopedToParam")
@_lifetime(ne: &x)
func scopedToParam(_ ne: inout NE, _ x: inout Int)

// No lifetime dependence: the parameter is still 'captures(none)'.
//
// CHECK-LABEL: declare{{.*}} swiftcc void @plainInout(ptr noalias align 8 captures(none) dereferenceable(8))
@_silgen_name("plainInout")
func plainInout(_ x: inout Int)

// A copied dependence doesn't depend on the parameter's address.
//
// CHECK-LABEL: declare{{.*}} swiftcc void @copyInout(ptr noalias captures(none))
@_silgen_name("copyInout")
@_lifetime(copy ne)
func copyInout(_ ne: inout NE) -> NE

public func callScopedInout(_ x: inout Int) {
  _ = scopedInout(&x)
}

public func callScopedBorrowIndirect(_ ao: AddressOnly) {
  _ = scopedBorrowIndirect(ao)
}

public func callScopedToParam(_ x: inout Int) {
  var ne = NE()
  scopedToParam(&ne, &x)
}

public func callPlainInout(_ x: inout Int) {
  plainInout(&x)
}

public func callCopyInout(_ ne: inout NE) {
  _ = copyInout(&ne)
}
