// RUN: %target-run-simple-swift | %FileCheck %s
// REQUIRES: executable_test

// https://github.com/swiftlang/swift/issues/52220
// 'super' can be used in the initializer of a lazy property, and is
// statically dispatched to the superclass implementation.

class Base {
  var name: String { "Base.name" }
  func greet() -> String { "Base.greet()" }
  subscript(i: Int) -> String { "Base[\(i)]" }
}

class Derived: Base {
  override var name: String { "Derived.name" }
  override func greet() -> String { "Derived.greet()" }
  override subscript(i: Int) -> String { "Derived[\(i)]" }

  lazy var superName = super.name
  lazy var selfName = self.name
  lazy var superGreet = super.greet()
  lazy var superSubscript = super[1]
  lazy var superInClosure: String = { super.name + " " + super.greet() }()
  lazy var superInLocalFunc: String = {
    func local() -> String { super[2] }
    return local()
  }()
}

let d = Derived()
// CHECK: Base.name
print(d.superName)
// CHECK-NEXT: Derived.name
print(d.selfName)
// CHECK-NEXT: Base.greet()
print(d.superGreet)
// CHECK-NEXT: Base[1]
print(d.superSubscript)
// CHECK-NEXT: Base.name Base.greet()
print(d.superInClosure)
// CHECK-NEXT: Base[2]
print(d.superInLocalFunc)
