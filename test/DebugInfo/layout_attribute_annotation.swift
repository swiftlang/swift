// RUN: %target-swift-frontend %s -emit-ir -gdwarf-types -enable-experimental-feature RawLayout -o - | %FileCheck %s
// RUN: %target-swift-frontend %s -emit-ir -gdwarf-types -enable-experimental-feature RawLayout -o - | %FileCheck %s --check-prefix=PLAIN

// REQUIRES: swift_feature_RawLayout

// Check that types whose layout an attribute dictates are annotated in debug
// info.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "Aligned"{{.*}}annotations: ![[ANNOT:[0-9]+]]
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "RawSized"{{.*}}annotations: ![[ANNOT]]
// CHECK-DAG: ![[ANNOT]] = !{![[ENTRY:[0-9]+]]}
// CHECK-DAG: ![[ENTRY]] = !{!"swift.LayoutAttribute", i1 true}

// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "RawLike"{{.*}}annotations: ![[ANNOT]]

// A type whose layout comes from its stored properties is not annotated.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "Plain"
// PLAIN-NOT: name: "Plain"{{.*}}annotations:

@_alignment(16)
struct Aligned {
  var x: Int8 = 5
}

@_rawLayout(size: 8, alignment: 8)
struct RawSized: ~Copyable {}

@_rawLayout(like: T)
struct RawLike<T>: ~Copyable {}

struct Plain {
  var x: Int8 = 1
}

func f(_ aligned: Aligned, _ raw: borrowing RawSized,
       _ like: borrowing RawLike<Int8>, _ plain: Plain) {
  let a = aligned
  let p = plain
}
