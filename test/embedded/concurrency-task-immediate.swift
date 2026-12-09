// Task.immediate and addImmediateTask pass their (defaulted, nil) executor
// preference as an owned task executor option record, which Embedded Swift's
// runtime must treat as "no preference".

// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -enable-experimental-feature Embedded -parse-as-library %s -c -o %t/a.o
// RUN: %target-embedded-link %target-clang-resource-dir-opt %t/a.o -o %t/a.out -L%swift_obj_root/lib/swift/embedded/%module-target-triple -lc++ -lswift_Concurrency %target-swift-default-executor-opt %target-embedded-concurrency-threading-shim -dead_strip
// RUN: %target-run %t/a.out | %FileCheck %s

// REQUIRES: executable_test
// REQUIRES: optimized_stdlib
// REQUIRES: OS=macosx || OS=wasip1
// REQUIRES: swift_feature_Embedded

import _Concurrency

@main
struct Main {
  static func main() async {
    // CHECK: immediate start
    // CHECK-NEXT: immediate body
    // CHECK-NEXT: immediate returned
    print("immediate start")
    let task = Task.immediate {
      print("immediate body")
      return 42
    }
    print("immediate returned")

    // CHECK-NEXT: immediate result: 42
    print("immediate result: \(await task.value)")

    // CHECK-NEXT: group sum: 6
    let sum = await withTaskGroup(of: Int.self) { group in
      for i in 1...3 {
        group.addImmediateTask { i }
      }
      var sum = 0
      for await value in group {
        sum += value
      }
      return sum
    }
    print("group sum: \(sum)")
  }
}
