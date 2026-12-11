// RUN: %target-swift-frontend %s -emit-ir -g -target %target-swift-5.1-abi-triple -o - | %FileCheck %s
// RUN: %target-swift-frontend %s -emit-ir -gdwarf-types -target %target-swift-5.1-abi-triple -o - | %FileCheck %s

// REQUIRES: objc_interop

import Foundation

// Check that the reference counting mode is encoded in debug info.

// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "ObjCSubclass",{{.*}} identifier: "$s{{.*}}12ObjCSubclassCD", annotations: ![[ANNOTS:[0-9]+]])
// CHECK-DAG: ![[ANNOTS]] = !{![[FLAG:[0-9]+]]}
// CHECK-DAG: ![[FLAG]] = !{!"swift.ObjCClass", i1 true}
class ObjCSubclass: NSObject {}

// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "Indirect",{{.*}} identifier: "$s{{.*}}8IndirectCD", annotations: ![[ANNOTS]])
class Indirect: ObjCSubclass {}

// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "Generic",{{.*}} identifier: "$s{{.*}}7GenericCyxGD", annotations: ![[ANNOTS]])
class Generic<T>: NSObject {}

// So does a class imported from Objective-C.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "NSObject",{{.*}} identifier: "$sSo8NSObjectCD", annotations: ![[ANNOTS]])

// A native class has no annotation.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "Native",{{.*}} identifier: "$s{{.*}}6NativeCD"){{$}}
class Native {}

// Neither does an @objc actor: it inherits from NSObject, but it is natively
// reference counted.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "ObjCActor",{{.*}} identifier: "$s{{.*}}9ObjCActorCD"){{$}}
@objc actor ObjCActor {}

func use<T>(_ t: T) {}

func f() {
  use(ObjCSubclass())
  use(Indirect())
  use(Generic<Int>())
  use(Native())
  use(ObjCActor())
}
