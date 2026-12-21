// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -Onone %t/Lib.swift -module-name Lib -emit-module -emit-module-path %t/Onone/Lib.swiftmodule -c -o %t/Onone/Lib.o
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -Onone -I %t/Onone %t/Main.swift -module-name Main -c -o %t/Onone/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Onone/Lib.o %t/Onone/Main.o -o %t/Onone/a.out
// RUN: %target-run %t/Onone/a.out | %FileCheck %s

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -O %t/Lib.swift -module-name Lib -emit-module -emit-module-path %t/O/Lib.swiftmodule -c -o %t/O/Lib.o
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library -wmo -O -I %t/O %t/Main.swift -module-name Main -c -o %t/O/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/O/Lib.o %t/O/Main.o -o %t/O/a.out
// RUN: %target-run %t/O/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

//--- Lib.swift

open class Root {
  public init() {}
  open var isLeaf: Bool { false }
}

open class Middle: Root {
  public override init() { super.init() }
  open func flaggedPairs(_ n: Int) -> [(Int, Bool)] { [(n, true)] }
}

public final class Leaf: Middle {
  public let pairs: [(Int, Int)]

  public init(count: Int) {
    pairs = [(count, count)]
    super.init()
  }

  public override var isLeaf: Bool { true }

  public override func flaggedPairs(_ n: Int) -> [(Int, Bool)] { fatalError() }
}

@inline(never)
public func pairCount(_ root: Root) -> Int {
  root.isLeaf ? (root as! Leaf).pairs.count : 0
}

//--- Main.swift

import Lib

@main
struct Main {
  static func main() {
    // CHECK: 0
    print(pairCount(Root()))
  }
}
