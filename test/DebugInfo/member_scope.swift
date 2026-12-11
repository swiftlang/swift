// RUN: %target-swift-frontend %s -emit-ir -gdwarf-types -o - | %FileCheck %s

// Check that members are under the correct scope.

public final class Storage {}
public protocol P1 {}
public protocol P2 {}

public struct Outer {
  public struct A {
    var x: Int32
    var y: Int64
  }
  public struct B {
    var x: Storage
  }
  public enum E {
    case empty
    case x(A)
  }
  // Cases can share a base name, which names their members.
  public enum Overloaded {
    case y(a: Int8)
    case y(a: Int8, b: String)
  }
  public enum GenericEnum<T> {
    case x(T)
    case z(T, Int)
  }
  public struct G<T> {
    var x: T
  }
  public typealias Alias1 = P1
  public typealias Alias2 = P2

  var e: E
  var overloaded: Overloaded
  var genericEnum: GenericEnum<Int>
  var b: B
  var g: G<Int>
  var alias1: any Alias1
  var alias2: any Alias2
}

public func use(_ o: Outer) {}

// Skip the code before the metadata, so the CHECK-DAGs below don't have to
// search through it.
// CHECK: !llvm.dbg.cu =

// CHECK-DAG: ![[A:[0-9]+]] = !DICompositeType(tag: DW_TAG_structure_type, name: "A",{{.*}} elements: ![[A_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV1AVD"
// CHECK-DAG: ![[A_ELTS]] = !{![[A_X:[0-9]+]], ![[A_Y:[0-9]+]]}
// CHECK-DAG: ![[A_X]] = !DIDerivedType(tag: DW_TAG_member, name: "x", scope: ![[A]],{{.*}} baseType: ![[INT32:[0-9]+]], size: 32)
// CHECK-DAG: ![[INT32]] = !DICompositeType(tag: DW_TAG_structure_type, name: "Int32"

// CHECK-DAG: ![[B:[0-9]+]] = !DICompositeType(tag: DW_TAG_structure_type, name: "B",{{.*}} elements: ![[B_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV1BVD"
// CHECK-DAG: ![[B_ELTS]] = !{![[B_X:[0-9]+]]}
// CHECK-DAG: ![[B_X]] = !DIDerivedType(tag: DW_TAG_member, name: "x", scope: ![[B]],{{.*}} baseType: ![[STORAGE:[0-9]+]], size: 64)
// CHECK-DAG: ![[STORAGE]] = !DICompositeType(tag: DW_TAG_structure_type, name: "Storage"

// CHECK-DAG: ![[E:[0-9]+]] = !DICompositeType(tag: DW_TAG_structure_type, name: "E",{{.*}} elements: ![[E_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV1EOD"
// CHECK-DAG: ![[E_ELTS]] = !{![[E_VP:[0-9]+]]}
// CHECK-DAG: ![[E_VP]] = !DICompositeType(tag: DW_TAG_variant_part,{{.*}} elements: ![[E_CASES:[0-9]+]])
// CHECK-DAG: ![[E_CASES]] = !{![[E_EMPTY:[0-9]+]], ![[E_X:[0-9]+]]}
// CHECK-DAG: ![[E_X]] = !DIDerivedType(tag: DW_TAG_member, name: "x", scope: ![[E_VP]],{{.*}} baseType: ![[A]], size: 128)

// Overloaded cases get a member each, scoped to the variant part, which has no
// identifier.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "Overloaded",{{.*}} elements: ![[O_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV10OverloadedOD"
// CHECK-DAG: ![[O_ELTS]] = !{![[O_VP:[0-9]+]]}
// CHECK-DAG: ![[O_VP]] = !DICompositeType(tag: DW_TAG_variant_part,{{.*}} elements: ![[O_CASES:[0-9]+]])
// CHECK-DAG: ![[O_CASES]] = !{![[O_Y1:[0-9]+]], ![[O_Y2:[0-9]+]]}
// CHECK-DAG: ![[O_Y1]] = !DIDerivedType(tag: DW_TAG_member, name: "y", scope: ![[O_VP]],{{.*}} size: 8)
// CHECK-DAG: ![[O_Y2]] = !DIDerivedType(tag: DW_TAG_member, name: "y", scope: ![[O_VP]],{{.*}} size: 192)

// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "GenericEnum",{{.*}} elements: ![[GE_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV11GenericEnumOy{{.*}}xGD"
// CHECK-DAG: ![[GE_ELTS]] = !{![[GE_VP:[0-9]+]]}
// CHECK-DAG: ![[GE_VP]] = !DICompositeType(tag: DW_TAG_variant_part,{{.*}} elements: ![[GE_CASES:[0-9]+]])
// CHECK-DAG: ![[GE_CASES]] = !{![[GE_X:[0-9]+]], ![[GE_Z:[0-9]+]]}
// CHECK-DAG: ![[GE_X]] = !DIDerivedType(tag: DW_TAG_member, name: "x", scope: ![[GE_VP]],

// CHECK-DAG: ![[G:[0-9]+]] = !DICompositeType(tag: DW_TAG_structure_type, name: "G",{{.*}} elements: ![[G_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV1GVy{{.*}}xGD"
// CHECK-DAG: ![[G_ELTS]] = !{![[G_X:[0-9]+]]}
// CHECK-DAG: ![[G_X]] = !DIDerivedType(tag: DW_TAG_member, name: "x", scope: ![[G]],

// An existential of a type alias is a struct with a single member.
// CHECK-DAG: ![[ALIAS1:[0-9]+]] = !DICompositeType(tag: DW_TAG_structure_type, name: "P1",{{.*}} elements: ![[ALIAS1_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV6Alias1aD"
// CHECK-DAG: ![[ALIAS1_ELTS]] = !{![[ALIAS1_C:[0-9]+]]}
// CHECK-DAG: ![[ALIAS1_C]] = !DIDerivedType(tag: DW_TAG_member, name: "$swift.constraint", scope: ![[ALIAS1]],
// CHECK-DAG: ![[ALIAS2:[0-9]+]] = !DICompositeType(tag: DW_TAG_structure_type, name: "P2",{{.*}} elements: ![[ALIAS2_ELTS:[0-9]+]],{{.*}} identifier: "$s{{.*}}5OuterV6Alias2aD"
// CHECK-DAG: ![[ALIAS2_ELTS]] = !{![[ALIAS2_C:[0-9]+]]}
// CHECK-DAG: ![[ALIAS2_C]] = !DIDerivedType(tag: DW_TAG_member, name: "$swift.constraint", scope: ![[ALIAS2]],
