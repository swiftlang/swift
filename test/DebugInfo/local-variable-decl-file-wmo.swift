// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-ir -g %t/First.swift %t/Second.swift -module-name M | %FileCheck %s

// In a whole-module build, locals and parameters are attributed to the file
// that declares them, not to the CU's main file.

// CHECK-DAG: !DILocalVariable(name: "a", arg: 1, {{.*}}file: ![[FIRST:[0-9]+]], line: 1,
// CHECK-DAG: !DILocalVariable(name: "firstLocal", {{.*}}file: ![[FIRST]], line: 2,
// CHECK-DAG: ![[FIRST]] = !DIFile(filename: "{{.*}}First.swift"
// CHECK-DAG: !DILocalVariable(name: "b", arg: 1, {{.*}}file: ![[SECOND:[0-9]+]], line: 1,
// CHECK-DAG: !DILocalVariable(name: "secondLocal", {{.*}}file: ![[SECOND]], line: 2,
// CHECK-DAG: ![[SECOND]] = !DIFile(filename: "{{.*}}Second.swift"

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
