// RUN: %target-swift-frontend -emit-ir -parse-as-library -module-name a -g %s -o - | %FileCheck %s

// Key path accessor thunks are scoped inside the type that declares the
// property, so they need a member declaration or they get rejected by
// the verifier.

public final class C {
  public var count: Int {
    get { 0 }
    set {}
  }
}

public struct S {
  public subscript(i: Int) -> Int {
    get { i }
    set {}
  }
}

public func keyPaths() -> [AnyKeyPath] { [\C.count, \S.[0]] }

// CHECK-DAG: ![[C:[0-9]+]] = !DICompositeType({{.*}}name: "C",{{.*}}identifier:
// CHECK-DAG: ![[S:[0-9]+]] = !DICompositeType({{.*}}name: "S",{{.*}}identifier:

// CHECK-DAG: distinct !DISubprogram(name: "count.get", linkageName: "$s1a1CC5countSivpACTK", scope: ![[C]],{{.*}} spFlags: DISPFlagDefinition,{{.*}} declaration: ![[C_GET:[0-9]+]]
// CHECK-DAG: ![[C_GET]] = !DISubprogram(name: "count.get", linkageName: "$s1a1CC5countSivpACTK", scope: ![[C]],
// CHECK-DAG: distinct !DISubprogram(name: "count.set", linkageName: "$s1a1CC5countSivpACTk", scope: ![[C]],{{.*}} spFlags: DISPFlagDefinition,{{.*}} declaration: ![[C_SET:[0-9]+]]
// CHECK-DAG: ![[C_SET]] = !DISubprogram(name: "count.set", linkageName: "$s1a1CC5countSivpACTk", scope: ![[C]],

// CHECK-DAG: distinct !DISubprogram(name: "subscript.get", linkageName: "$s1a1SVyS2icipACTK", scope: ![[S]],{{.*}} spFlags: DISPFlagDefinition,{{.*}} declaration: ![[S_GET:[0-9]+]]
// CHECK-DAG: ![[S_GET]] = !DISubprogram(name: "subscript.get", linkageName: "$s1a1SVyS2icipACTK", scope: ![[S]],
// CHECK-DAG: distinct !DISubprogram(name: "subscript.set", linkageName: "$s1a1SVyS2icipACTk", scope: ![[S]],{{.*}} spFlags: DISPFlagDefinition,{{.*}} declaration: ![[S_SET:[0-9]+]]
// CHECK-DAG: ![[S_SET]] = !DISubprogram(name: "subscript.set", linkageName: "$s1a1SVyS2icipACTk", scope: ![[S]],
