// A module that forms key paths doesn't serialize its specializations of the
// key path classes' methods. A client that uses those key paths creates its
// own specializations.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -parse-as-library %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule -module-name Lib
// RUN: %target-sil-opt -enable-experimental-feature Embedded %t/Lib.swiftmodule -module-name Lib -o %t/Lib.sil
// RUN: %FileCheck --check-prefix=SIL %s < %t/Lib.sil
// RUN: %FileCheck --check-prefix=NOSER %s < %t/Lib.sil
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -I%t -parse-as-library %t/Main.swift -o %t/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Main.o %t/Lib.o -o %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

// Specializations of the vtable entries of KeyPath<S, Int> and
// WritableKeyPath<S, Int> appear at most as declarations without bodies.
// Specializations that serialized code calls, such as swift_getAtKeyPath from
// readAny(), are still serialized.
// NOSER-NOT: sil {{.*}}[serialized]{{.*}}@$es7KeyPathC21_projectReadOnlyAsAny{{.*}}3Lib1SV
// NOSER-NOT: sil {{.*}}[serialized]{{.*}}@$es7KeyPathCfD3Lib1SV
// NOSER-NOT: sil {{.*}}[serialized]{{.*}}@$es15WritableKeyPathC22_projectMutableAddress{{.*}}3Lib1SV
// NOSER-NOT: sil {{.*}}[serialized]{{.*}}@$es15WritableKeyPathCfD3Lib1SV
// NOSER-NOT: sil {{.*}}[serialized]{{.*}}@$es19RawKeyPathComponentV22_projectMutableAddress{{.*}}3Lib1SV
// SIL: sil shared [serialized]{{.*}}@$e18swift_getAtKeyPath3Lib1SV_SiTg5

//--- Lib.swift

public struct S {
  var v = 1
  public var x: Int {
    get { v }
    set { v = newValue }
  }
  public init() {}
}

public let ro: KeyPath<S, Int> = \S.x
public let rw: WritableKeyPath<S, Int> = \S.x
public let paths: [AnyKeyPath] = [\S.x]

public func readAny(_ s: S) -> Int {
  s[keyPath: paths[0] as! KeyPath<S, Int>]
}

//--- Main.swift

import Lib

@main
struct Main {
  static func main() {
    var s = S()
    s[keyPath: rw] = 41
    // CHECK: 42
    print(s[keyPath: ro] + 1)
    // CHECK-NEXT: 41
    print(readAny(s))
  }
}
