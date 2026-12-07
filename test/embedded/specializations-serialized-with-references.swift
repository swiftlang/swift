// Specializations aren't serialized on their own, but along with the
// serialized code that refers to them: here, a global's static initializer and
// a specialized key path pattern.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -parse-as-library %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule -module-name Lib
// RUN: %target-sil-opt -enable-experimental-feature Embedded %t/Lib.swiftmodule -module-name Lib | %FileCheck --check-prefix=GLOBAL %s
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -I%t -parse-as-library %t/Main.swift -o %t/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Main.o %t/Lib.o -o %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// Only emit the module: emitting code for a key path that escapes a generic
// function currently crashes IRGen in Embedded Swift.
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -emit-module -parse-as-library %t/KeyPathLib.swift -emit-module-path %t/KeyPathLib.swiftmodule -module-name KeyPathLib
// RUN: %target-sil-opt -enable-experimental-feature Embedded %t/KeyPathLib.swiftmodule -module-name KeyPathLib | %FileCheck --check-prefix=KEYPATH %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

// GLOBAL: sil_global [serialized] [let] @$e3Lib2fnyS2icvp
// GLOBAL-NEXT: // function_ref specialized twice<A>(_:)
// GLOBAL-NEXT: function_ref @$e3Lib5twiceyxxSjRzlFSi_Tg5
// GLOBAL: sil shared [serialized]{{.*}}@$e3Lib5twiceyxxSjRzlFSi_Tg5 :

// KEYPATH: sil shared [serialized] [thunk]{{.*}}@$e10KeyPathLib3BoxV5valuexvplACyxGTKSi_TG5 :

//--- Lib.swift

@inline(never)
public func twice<T: Numeric>(_ x: T) -> T { x + x }

public let fn: (Int) -> Int = twice

//--- Main.swift

import Lib

@main
struct Main {
  static func main() {
    // CHECK: 42
    print(fn(21))
  }
}

//--- KeyPathLib.swift

public struct Box<T> {
  var stored: T
  public init(_ v: T) { stored = v }
  public var value: T {
    get { stored }
    set { stored = newValue }
  }
}

@inline(never)
func makeKeyPath<T>(_: T.Type) -> KeyPath<Box<T>, T> { \Box<T>.value }

public func readValue(_ b: Box<Int>) -> Int {
  b[keyPath: makeKeyPath(Int.self)]
}
