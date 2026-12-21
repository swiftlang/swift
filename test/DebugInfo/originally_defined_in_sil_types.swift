// RUN: %target-swift-frontend -parse-as-library %s -emit-ir -g \
// RUN:   -enable-round-trip-debug-types -o - | %FileCheck %s

// REQUIRES: OS=macosx

// The round-trip check must be skipped for types whose mangled name respects
// @_originallyDefinedIn, including when the moved type is only reachable
// through the parameters of a SIL function type or the fields of a SIL box.

@_originallyDefinedIn(
     module: "Other", iOS 2.0, macOS 2.0, tvOS 2.0, watchOS 2.0)
@available(iOS 1.0, macOS 1.0, tvOS 1.0, watchOS 1.0, *)
public struct Thing {
  public init() {}
}

// A generic function type taking a moved type.
public func generic<R>(_ body: (Thing) -> R) -> R { body(Thing()) }

// A closure that captures and mutates a var of a moved type.
public func boxed() -> () -> Void {
  var t = Thing()
  return { t = Thing() }
}

// CHECK-DAG: !DISubprogram(name: "generic"
// CHECK-DAG: !DISubprogram(name: "boxed"
// CHECK-DAG: $s5Other5ThingV
