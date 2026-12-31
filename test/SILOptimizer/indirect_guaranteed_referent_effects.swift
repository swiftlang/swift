// RUN: %empty-directory(%t)
// RUN: %target-build-swift -parse-as-library -O -module-name main %s -o %t/test
// RUN: %target-codesign %t/test
// RUN: %target-run %t/test | %FileCheck %s
// RUN: %target-build-swift -parse-as-library -Osize -module-name main %s -o %t/test-size
// RUN: %target-codesign %t/test-size
// RUN: %target-run %t/test-size | %FileCheck %s
// REQUIRES: executable_test
// REQUIRES: optimized_stdlib

protocol P {}
struct Q: P {}
final class Box { var n = 0 }
struct ObjectHolder {
  let p: any P
  let box: Box
  @inline(never) func run() { box.n += 1 }
}
struct ClosureHolder {
  let p: any P
  let change: () -> Void
  @inline(never) func run() { change() }
}
@inline(never) func objectCase() {
  let box = Box()
  let holder = ObjectHolder(p: Q(), box: box)
  holder.run()
  print(box.n)
}
@inline(never) func closureCase() {
  var count = 0
  let holder = ClosureHolder(p: Q(), change: { count += 1 })
  holder.run()
  print(count)
}
struct Value {
  var id: any Sendable = 0
  var count = 0
}
@inline(never) func readsInLoop(_ rounds: Int) {
  var count = 0
  var sum = 0
  let holder = ClosureHolder(p: Q(), change: { count += 1 })
  for _ in 0..<rounds {
    holder.run()
    sum += count
  }
  print(sum)
}
@inline(never) func copyBeforeCall() {
  var value = Value()
  let holder = ClosureHolder(p: Q(), change: { value.count = 7 })
  let before = value
  holder.run()
  print(before.count, value.count)
}
struct PureValue {
  let p: any P
  let n: Int
  @inline(never) func read() -> Int { n }
}
@inline(never) func valueControl() {
  let held = PureValue(p: Q(), n: 9)
  print(held.read(), held.n)
}
@main struct Main {
  static func main() {
    objectCase()
    closureCase()
    readsInLoop(CommandLine.arguments.count + 2)
    copyBeforeCall()
    valueControl()
  }
}
// CHECK: 1
// CHECK-NEXT: 1
// CHECK-NEXT: 6
// CHECK-NEXT: 0 7
// CHECK-NEXT: 9 9
