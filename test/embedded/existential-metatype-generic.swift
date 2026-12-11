// RUN: %target-run-simple-swift(-enable-experimental-feature Embedded -parse-as-library -wmo %target-embedded-posix-shim) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature Embedded -parse-as-library -wmo -O %target-embedded-posix-shim) | %FileCheck %s
// RUN: %target-run-simple-swift(-enable-experimental-feature Embedded -parse-as-library -wmo -Osize %target-embedded-posix-shim) | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: swift_feature_Embedded

// rdar://191626679
// Calling a static protocol requirement through an existential metatype
// created from a generic conformer's metatype must use a specialized witness table.

protocol P {
  static func f()
}

struct Gen<L>: P {
  static func f() { print("Gen<\(L.self == Int.self ? "Int" : "?")>.f") }
}

struct NonGen: P {
  static func f() { print("NonGen.f") }
}

struct Box {
  var type: any P.Type
}

@inline(never)
func make() -> any P.Type {
  return Gen<Int>.self
}

@inline(never)
func callLocal() {
  let t: any P.Type = Gen<Int>.self
  t.f()
}

@inline(never)
func callThroughBox() {
  Box(type: Gen<Int>.self).type.f()
}

@inline(never)
func callThroughArg(_ t: any P.Type) {
  t.f()
}

@main
struct Main {
  static func main() {
    // CHECK: Gen<Int>.f
    callLocal()
    // CHECK-NEXT: Gen<Int>.f
    callThroughBox()
    // CHECK-NEXT: Gen<Int>.f
    make().f()
    // CHECK-NEXT: Gen<Int>.f
    callThroughArg(Gen<Int>.self)
    // CHECK-NEXT: NonGen.f
    callThroughArg(NonGen.self)
  }
}
