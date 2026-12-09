// A specialization that isn't exported, such as an entry of the specialized
// vtable of _ContiguousArrayStorage<Point>, is serialized only along with code
// that refers to it. Clients create their own copy, so the module must not
// contain a declaration of it either: reading the module back would find a
// public function without a body.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -parse-as-library %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule -module-name Lib
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -emit-sil -sil-verify-all %t/Lib.swiftmodule -module-name Lib | %FileCheck --check-prefix=MODULE %s
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -I%t -parse-as-library %t/Main.swift -o %t/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Main.o %t/Lib.o -o %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

// Reading the module back must not find a public declaration without a body
// of the specialized _ContiguousArrayStorage<Point>.canStoreElements.
// MODULE: sil @$e3Lib10makePointsSayAA5PointVGyF :

//--- Lib.swift

public struct Point {
  var x, y: Int
}

public func makePoints() -> [Point] {
  var points: [Point] = []
  points.append(Point(x: 1, y: 2))
  return points
}

//--- Main.swift

import Lib

@main
struct Main {
  static func main() {
    // CHECK: 1
    print(makePoints().count)
  }
}
