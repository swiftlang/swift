// A key path formed in a generic context and specialized is emitted as a
// static instance of the class its pattern calls for, which isn't necessarily
// its static type: a key path to a settable property is a WritableKeyPath even
// when it is typed as a KeyPath or AnyKeyPath. That class needs a specialized
// vtable, too.

// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend %s -enable-experimental-feature Embedded -wmo -parse-as-library -c -o %t/onone.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/onone.o -o %t/onone.out
// RUN: %target-run %t/onone.out | %FileCheck %s
// RUN: %target-swift-frontend %s -O -enable-experimental-feature Embedded -wmo -parse-as-library -c -o %t/opt.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/opt.o -o %t/opt.out
// RUN: %target-run %t/opt.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: swift_feature_Embedded

public struct Box<T> {
  var stored: T
  public init(_ v: T) { stored = v }
  public var value: T {
    get { stored }
    set { stored = newValue }
  }
  public var readOnly: T { stored }
}

@inline(never)
func makeKeyPath<T>(_: T.Type) -> KeyPath<Box<T>, T> { \Box<T>.value }

@inline(never)
func makeReadOnlyKeyPath<T>(_: T.Type) -> KeyPath<Box<T>, T> {
  \Box<T>.readOnly
}

@inline(never)
func makeKeyPaths<T>(_: T.Type) -> [AnyKeyPath] {
  [\Box<T>.value, \Box<T>.readOnly]
}

@main
struct Main {
  static func main() {
    let b = Box(42)
    // CHECK: 42
    print(b[keyPath: makeKeyPath(Int.self)])
    // CHECK-NEXT: 42
    print(b[keyPath: makeReadOnlyKeyPath(Int.self)])

    let paths = makeKeyPaths(Int.self)
    // CHECK-NEXT: 2
    print(paths.count)
    // CHECK-NEXT: writable
    print(paths[0] is WritableKeyPath<Box<Int>, Int> ? "writable" : "read-only")
    // CHECK-NEXT: read-only
    print(paths[1] is WritableKeyPath<Box<Int>, Int> ? "writable" : "read-only")
  }
}
