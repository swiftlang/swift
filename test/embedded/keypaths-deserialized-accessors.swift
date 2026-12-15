// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -Onone %t/Lib.swift -module-name Lib -emit-module -emit-module-path %t/Onone/Lib.swiftmodule -c -o %t/Onone/Lib.o
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -Onone -I %t/Onone %t/WitnessTable.swift -module-name WitnessTable -c -o %t/Onone/WitnessTable.o
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -Onone -I %t/Onone %t/LocalAccessor.swift -module-name LocalAccessor -c -o %t/Onone/LocalAccessor.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Onone/Lib.o %t/Onone/WitnessTable.o -o %t/Onone/witness-table.out
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Onone/Lib.o %t/Onone/LocalAccessor.o -o %t/Onone/local-accessor.out
// RUN: %target-run %t/Onone/witness-table.out | %FileCheck %s --check-prefix=WITNESS-TABLE
// RUN: %target-run %t/Onone/local-accessor.out | %FileCheck %s --check-prefix=LOCAL-ACCESSOR

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -O %t/Lib.swift -module-name Lib -emit-module -emit-module-path %t/O/Lib.swiftmodule -c -o %t/O/Lib.o
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -O -I %t/O %t/WitnessTable.swift -module-name WitnessTable -c -o %t/O/WitnessTable.o
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -O -I %t/O %t/LocalAccessor.swift -module-name LocalAccessor -c -o %t/O/LocalAccessor.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/O/Lib.o %t/O/WitnessTable.o -o %t/O/witness-table.out
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/O/Lib.o %t/O/LocalAccessor.o -o %t/O/local-accessor.out
// RUN: %target-run %t/O/witness-table.out | %FileCheck %s --check-prefix=WITNESS-TABLE
// RUN: %target-run %t/O/local-accessor.out | %FileCheck %s --check-prefix=LOCAL-ACCESSOR

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

//--- Lib.swift

public protocol Labeled {
  var label: Int { get }
  static var children: [AnyKeyPath] { get }
}

extension Labeled {
  public var doubledLabel: Int { label * 2 }
}

public struct Node: Labeled {
  public var label: Int { 21 }
  public var child: Int { 1 }
  public init() {}
  public static let children: [AnyKeyPath] = [\Self.child]
}

public struct Leaf {
  public var child: Int { 2 }
  public init() {}
  public static let children: [AnyKeyPath] = [\Self.child]
}

//--- WitnessTable.swift

import Lib

// Only the `Node: Labeled` witness table refers to `Node.children`.
@main
struct Main {
  static func main() {
    // WITNESS-TABLE: 42
    print(Node().doubledLabel)
  }
}

//--- LocalAccessor.swift

import Lib

// `\Leaf.child` makes this module emit its own accessors for `Leaf.child`.
// `Leaf.children` from `Lib` refers to the same accessors.
@main
struct Main {
  static func main() {
    // LOCAL-ACCESSOR: true
    print(Leaf.children.first == \Leaf.child)
  }
}
