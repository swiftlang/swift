// RUN: %target-swift-frontend %s -emit-ir -g -import-objc-header %S/Inputs/CFType.h -o - | %FileCheck %s

// REQUIRES: objc_interop

// A CF type is a pointer to a struct in the Clang debug info, so the debugger
// can't tell that it is imported as a class.
// CHECK-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "CFDebugInfoType"{{.*}}annotations: ![[ANNOT:[0-9]+]]
// CHECK-DAG: ![[ANNOT]] = !{![[ENTRY:[0-9]+]]}
// CHECK-DAG: ![[ENTRY]] = !{!"swift.CFType", i1 true}

func f(_ value: CFDebugInfoType) {
  let local = value
}
