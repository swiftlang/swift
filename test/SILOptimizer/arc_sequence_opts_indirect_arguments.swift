// RUN: %target-run-simple-swift(-O) | %FileCheck %s

// REQUIRES: executable_test

// Check that ARCSequenceOpts does not remove the retain/release which keeps an
// object alive while a call uses it through an indirect argument.

final class Object {
  let number: Int

  init(_ number: Int) { self.number = number }

  deinit { print("deinit \(number)") }
}

final class Owner {
  var object = Object(1)
}

let owner = Owner()

@_optimize(none)
func replaceObject<T>(_ value: T) {
  print("begin")
  owner.object = Object(2)
  print("end")
}

@inline(never)
func passObject(of owner: Owner) {
  replaceObject(owner.object)
}

// CHECK:      begin
// CHECK-NEXT: end
// CHECK-NEXT: deinit 1
passObject(of: owner)

@_optimize(none)
func addAll<S: Sequence>(_ numbers: inout [Int], _ other: S)
  where S.Element == Int {
  numbers[0] = 99
  for number in other {
    numbers.append(number)
  }
}

@inline(never)
func addCopy(_ count: Int) -> [Int] {
  var numbers = [Int](repeating: 1, count: count)
  let copy = numbers
  addAll(&numbers, copy)
  return numbers
}

// CHECK-NEXT: [99, 1, 1, 1, 1, 1]
print(addCopy(3))
