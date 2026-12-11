// RUN: %target-run-simple-swift(-Osize -Xfrontend -sil-verify-all) | %FileCheck %s
// REQUIRES: executable_test

class Base {
  let argument: Bool
  init(argument: Bool) { self.argument = argument }
}

final class Derived: Base {
  private var value: Int?

  init(flag: Bool, value: Int?) {
    self.value = value
    super.init(argument: flag && self.value == nil)
  }
}

@inline(never)
func argument(flag: Bool, value: Int?) -> Bool {
  Derived(flag: flag, value: value).argument
}

// CHECK: true
// CHECK-NEXT: false
// CHECK-NEXT: false
print(argument(flag: true, value: nil))
print(argument(flag: false, value: nil))
print(argument(flag: true, value: 0))
