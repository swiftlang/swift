// A client that forms the same key path to a computed property as a function
// serialized by another module must emit a key path thunk that the
// deserialized function can refer to.
// https://github.com/swiftlang/swift/issues/95004

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -enable-experimental-feature Embedded -c -parse-as-library %t/Lib.swift -o %t/Lib.o -emit-module -emit-module-path %t/Lib.swiftmodule -module-name Lib
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -c -I%t -parse-as-library %t/Main.swift -o %t/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/Main.o %t/Lib.o -o %t/a.out
// RUN: %target-run %t/a.out | %FileCheck %s

// RUN: %empty-directory(%t/opt)
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -parse-as-library %t/Lib.swift -o %t/opt/Lib.o -emit-module -emit-module-path %t/opt/Lib.swiftmodule -module-name Lib
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -O -c -I%t/opt -parse-as-library %t/Main.swift -o %t/opt/Main.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/opt/Main.o %t/opt/Lib.o -o %t/opt/a.out
// RUN: %target-run %t/opt/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

//--- Lib.swift

public struct Settings {
  public init() {}

  var storage = 1

  public var theme: Int {
    get { storage }
    set { storage = newValue }
  }

  public subscript(i: Int) -> Int {
    get { storage + i }
    set { storage = newValue - i }
  }
}

public struct ThemeLabel {
  let keyPath: KeyPath<Settings, Int> = \.theme
  let writableKeyPath: WritableKeyPath<Settings, Int> = \.theme
  let subscriptKeyPath: WritableKeyPath<Settings, Int> = \.[1]

  public init() {}

  public func read(_ settings: Settings) -> Int {
    settings[keyPath: keyPath]
  }

  public func write(_ settings: inout Settings, _ value: Int) {
    settings[keyPath: writableKeyPath] = value
  }

  public func writeSubscript(_ settings: inout Settings, _ value: Int) {
    settings[keyPath: subscriptKeyPath] = value
  }
}

//--- Main.swift

import Lib

@main
struct Main {
  static func main() {
    let label = ThemeLabel()
    var settings = Settings()

    let kp = \Settings.theme
    let wkp: WritableKeyPath<Settings, Int> = \Settings.theme
    let skp: WritableKeyPath<Settings, Int> = \Settings.[1]

    // CHECK: 1
    print(label.read(settings))
    label.write(&settings, 5)
    // CHECK-NEXT: 5
    print(settings[keyPath: kp])
    settings[keyPath: wkp] = 7
    // CHECK-NEXT: 7
    print(label.read(settings))
    label.writeSubscript(&settings, 10)
    // CHECK-NEXT: 10
    print(settings[keyPath: skp])
  }
}
