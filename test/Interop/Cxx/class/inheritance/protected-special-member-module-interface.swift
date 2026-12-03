// RUN: %target-swift-ide-test -print-module -module-to-print=ProtectedSpecialMember -I %S/Inputs -source-filename=x -cxx-interoperability-mode=default | %FileCheck %s

// Classes that can only be used as base classes are imported so that derived
// classes can use their members.

// CHECK:      struct ProtectedDtor {
// CHECK-NEXT:   init(fromBase: CInt)
// CHECK-NEXT:   init()
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT: }

// CHECK:      struct InheritsProtectedDtor {
// CHECK-NEXT:   init()
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   var inDerived: CInt
// CHECK-NEXT: }

// CHECK:      struct PrivatelyInheritsProtectedDtor {
// CHECK-NEXT:   init()
// CHECK-NEXT:   var inDerived: CInt
// CHECK-NEXT:   mutating func setFromBase(_ v: CInt)
// CHECK-NEXT: }

// CHECK:      struct ProtectedCopy {
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   init()
// CHECK-NEXT: }

// CHECK:      struct InheritsProtectedCopy {
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   init()
// CHECK-NEXT:   func getFromBase() -> CInt
// CHECK-NEXT:   mutating func setFromBase(_ x: CInt)
// CHECK-NEXT: }

// CHECK:      struct PrivatelyInheritsProtectedCopy {
// CHECK-NEXT:   init()
// CHECK-NEXT:   func getFromBase() -> CInt
// CHECK-NEXT:   mutating func setFromBase(_ x: CInt)
// CHECK-NEXT: }

// CHECK:      struct PrivatelyInheritsPrivatelyInheritsProtectedCopy {
// CHECK-NEXT:   init()
// CHECK-NEXT: }

// CHECK:      struct ProtectedMove : ~Copyable {
// CHECK-NEXT:   init(fromBase: CInt)
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   init()
// CHECK-NEXT: }

// CHECK:      struct InheritsProtectedMove : ~Copyable {
// CHECK-NEXT:   init()
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   func getFromBase() -> CInt
// CHECK-NEXT:   mutating func setFromBase(_ x: CInt)
// CHECK-NEXT: }

// CHECK:      struct ProtectedCopyWithMove : ~Copyable {
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   init()
// CHECK-NEXT: }

// CHECK:      struct InheritsProtectedCopyWithMove {
// CHECK-NEXT:   init()
// CHECK-NEXT:   var fromBase: CInt
// CHECK-NEXT:   func getFromBase() -> CInt
// CHECK-NEXT:   mutating func setFromBase(_ x: CInt)
// CHECK-NEXT: }

// CHECK:      struct IdentifierBase {
// CHECK-NEXT:   @available(*, deprecated, message: "This zero-initializes the backing memory of the struct
// CHECK-NEXT:   init()
// CHECK-NEXT:   func toInt() -> CInt
// CHECK-NEXT:   var identifier: CInt
// CHECK-NEXT: }

// The specialization of Identifier has toInt() from IdentifierBase.
// CHECK:      struct Identifier<IdentifierTag> {
// CHECK-NEXT:   @available(*, deprecated, message: "This zero-initializes the backing memory of the struct
// CHECK-NEXT:   init()
// CHECK-NEXT:   func toInt() -> CInt
// CHECK-NEXT:   init(_ identifier: CInt)
// CHECK-NEXT: }
// CHECK-NEXT: typealias TaggedIdentifier = Identifier<IdentifierTag>
// CHECK-NEXT: func asIdentifierBase(_ id: UnsafeMutablePointer<TaggedIdentifier>!) -> UnsafeMutablePointer<IdentifierBase>!
