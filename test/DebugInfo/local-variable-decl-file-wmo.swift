// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-ir -g %t/First.swift %t/Second.swift -module-name M | %FileCheck %s
// RUN: %target-swift-frontend -emit-ir -gdwarf-types %t/First.swift %t/Second.swift -module-name M | %FileCheck %s --check-prefixes=CHECK,TYPES

// In a whole-module build, locals, parameters and classes are attributed to the
// file that declares them, not to the CU's main file. A local after a
// #sourceLocation is attributed to the file it names.

// CHECK-DAG: !DILocalVariable(name: "a", arg: 1, {{.*}}file: ![[FIRST:[0-9]+]], line: 1,
// CHECK-DAG: !DILocalVariable(name: "firstLocal", {{.*}}file: ![[FIRST]], line: 2,
// CHECK-DAG: ![[FIRST]] = !DIFile(filename: "{{.*}}First.swift"
// CHECK-DAG: !DILocalVariable(name: "b", arg: 1, {{.*}}file: ![[SECOND:[0-9]+]], line: 1,
// CHECK-DAG: !DILocalVariable(name: "secondLocal", {{.*}}file: ![[SECOND]], line: 2,
// CHECK-DAG: ![[SECOND]] = !DIFile(filename: "{{.*}}Second.swift"
// CHECK-DAG: !DILocalVariable(name: "remappedLocal", {{.*}}file: ![[OTHER:[0-9]+]], line: 100,
// CHECK-DAG: ![[OTHER]] = !DIFile(filename: "{{.*}}Other.swift"

// TYPES-DAG: !DICompositeType(tag: DW_TAG_structure_type, name: "SecondClass", {{.*}}file: ![[SECOND]], line: 6,

//--- First.swift
public func first(_ a: Int) -> Int {
  let firstLocal = a + 1
  return firstLocal
}

//--- Second.swift
public func second(_ b: Int) -> Int {
  let secondLocal = b * 2
  return secondLocal
}

public class SecondClass {}

public func makeSecondClass() {
  let c = SecondClass()
  _ = c
}

public func remapped(_ r: Int) -> Int {
#sourceLocation(file: "Other.swift", line: 100)
  let remappedLocal = r + 1
#sourceLocation()
  return remappedLocal
}
