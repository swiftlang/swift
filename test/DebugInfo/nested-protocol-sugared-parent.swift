// RUN: %target-swift-frontend %s -emit-ir -g -module-name main -o - | %FileCheck %s

// A protocol nested in a type and spelled through a typealias of that type
// is a ProtocolType with a sugared parent, which the DWARF mangling must
// tolerate.

public enum NS {}
public typealias TA = NS

public protocol Renderable {
  associatedtype Output
}

extension TA {
  public protocol View: Renderable where Output == UInt8 {}
}

extension TA {
  public struct AnyView {
    public let base: any TA.View
    public init(_ base: any TA.View) { self.base = base }
  }
}

public func f(_ x: any TA.View, _ y: (any TA.View)?, _ z: (any TA.View).Type) {}

// CHECK-DAG: !DILocalVariable(name: "base", arg: 1, {{.*}}type: ![[EXIST_LET:[0-9]+]]
// CHECK-DAG: !DILocalVariable(name: "x", arg: 1, {{.*}}type: ![[EXIST_LET]]
// CHECK-DAG: ![[EXIST_LET]] = !DIDerivedType(tag: DW_TAG_const_type, baseType: ![[EXIST:[0-9]+]])
// CHECK-DAG: ![[EXIST]] = !DICompositeType({{.*}}name: "View", {{.*}}identifier: "$s4main2NSO4View_pD"
// CHECK-DAG: !DICompositeType({{.*}}identifier: "$s4main2NSO4View_pSgD"
// CHECK-DAG: !DICompositeType({{.*}}identifier: "$s4main2NSO4View_pXMtD"
