// RUN: %target-swift-frontend -O -module-name test -emit-sil %s | %FileCheck %s

// The requirement `get` adds the conformance requirement `A: Hashable` to `Self`. In the witness
// thunk of `S<T>: P`, this is the requirement `T: Hashable`, which the conformance doesn't provide.
// When the call of `get` in the specialization of `callGet` is devirtualized, the substitutions of
// the witness thunk still need the conformance `Int: Hashable`.

public protocol P {
  associatedtype A
  func get<U: Hashable>(_ u: U) -> Int where U == A
}

public struct S<T>: P {
  public typealias A = T
  public func get(_ u: T) -> Int where T: Hashable { u.hashValue }
}

// CHECK-LABEL: sil shared [noinline] @$s4test7callGet{{.*}}AA1SVySiG_Tg5{{.*}} : $@convention(thin) (Int) -> Int {
// CHECK-NOT:     witness_method
// CHECK:         [[F:%[0-9]+]] = function_ref @$sSi9hashValueSivg
// CHECK:         apply [[F]](%0)
// CHECK:       } // end sil function '$s4test7callGet{{.*}}AA1SVySiG_Tg5{{.*}}'
@inline(never)
func callGet<X: P>(_ x: X, _ a: X.A) -> Int where X.A: Hashable {
  return x.get(a)
}

public func test() -> Int {
  return callGet(S<Int>(), 27)
}
