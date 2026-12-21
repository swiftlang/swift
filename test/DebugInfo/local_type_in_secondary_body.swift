// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-ir -g -enable-round-trip-debug-types %t/Secondary.swift -primary-file %t/Primary.swift -module-name M | %FileCheck %s

//--- Secondary.swift
func foo() {
  // The #sourceLocation is here just to ensure eager parsing.
#sourceLocation(file: "a.swift", line: 1)
  struct FuncLocal {}
#sourceLocation()
}

var x: Int {
  didSet {
    // The #sourceLocation is here just to ensure eager parsing.
#sourceLocation(file: "a.swift", line: 1)
    struct DidSetLocal {}
#sourceLocation()
  }
}

//--- Primary.swift
func primary() {
  struct PrimaryLocal {}
  let value = PrimaryLocal()
  _ = value
}

// Make sure round-trip checking does not kick discriminator computatation of
// `foo` since secondary function bodies are skipped and cannot have
// discriminators. Discriminator computation for `x` *will* be kicked since it's
// not skipped. This doesn't currently cause an issue, but we ought to either
// enforce that discriminator computation requires type-checked AST, or make it
// lazy for autoclosures same as macros.

// CHECK-NOT: FuncLocal
// CHECK-NOT: DidSetLocal
// CHECK: !DICompositeType(tag: DW_TAG_structure_type, name: "PrimaryLocal", {{.*}}identifier: "$s1M7primaryyyF12PrimaryLocalL_VD")
// CHECK-NOT: FuncLocal
// CHECK-NOT: DidSetLocal
