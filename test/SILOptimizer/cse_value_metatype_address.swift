// RUN: %target-run-simple-swift(-O) | %FileCheck %s

// REQUIRES: executable_test

// rdar://194201599
//
// `type(of: x)` for a `var x` is a `value_metatype` of the address of `x`, so it
// reads the dynamic type of the value currently stored there. CSE must not merge
// two of them across a store to `x`.

class Base {}
class Sub1: Base {}
class Sub2: Base {}

protocol Runner {
  func run<T>(_ a: T, _ b: T)
}

struct Impl: Runner {
  @inline(never)
  func run<T>(_ a: T, _ b: T) {
    var x = a
    let before = type(of: x)
    x = b
    let after = type(of: x)
    print("type(of: x) before and after x = b: \(before) \(after)")
  }
}

// Call through an existential so `run` is reached via its witness.
@inline(never)
func use(_ r: any Runner) {
  r.run(Sub1() as Base, Sub2() as Base)
}

// CHECK: type(of: x) before and after x = b: Sub1 Sub2
use(Impl())
