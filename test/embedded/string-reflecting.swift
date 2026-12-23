// RUN: %target-run-simple-swift(-enable-experimental-feature Embedded -parse-as-library -runtime-compatibility-version none -wmo %target-embedded-posix-shim) | %FileCheck --match-full-lines %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx || OS=linux-gnu || OS=wasip1
// REQUIRES: swift_feature_Embedded

struct DebugOnly: CustomDebugStringConvertible {
  var debugDescription: String { "debug only" }
}

struct Both: CustomStringConvertible, CustomDebugStringConvertible {
  var description: String { "description" }
  var debugDescription: String { "debug description" }
}

func reflect<T: CustomDebugStringConvertible>(_ value: T) -> String {
  String(reflecting: value)
}

@main
struct Main {
  static func main() {
    print(reflect(DebugOnly()))
    print(String(reflecting: Both()))
    let descriptions = [Both()].map(String.init)
    print(descriptions[0])
  }
}

// CHECK: debug only
// CHECK-NEXT: debug description
// CHECK-NEXT: description
