// RUN: %target-swift-frontend -O -parse-as-library -module-name test -emit-sil %s | %FileCheck %s

// Check that the EagerSpecializer doesn't crash for partial specializations of
// functions with multiple generic parameters where the dispatch needs
// layout checks (rdar://195144498).

@inline(never)
func use<T>(_ t: T) { print(t) }

public protocol Ctx: AnyObject { func tick() }

public final class Prop<Value: Numeric, Context: Ctx> {
  var v: Value
  unowned let c: Context
  public init(_ v: Value, _ c: Context) { self.v = v; self.c = c }

  // `Context` is already class-bound in the original signature. The
  // reference-counted check for it is constant folded away.
  // CHECK-LABEL: sil @$s4test4PropC4stepyxxF :
  // CHECK-NOT:     builtin "canBeClass"
  // CHECK:         metatype $@thick Double.Type
  // CHECK-NOT:     builtin "canBeClass"
  // CHECK:       } // end sil function '$s4test4PropC4stepyxxF'
  @_specialize(kind: partial, where Value == Double)
  public func step(_ d: Value) -> Value { v += d; c.tick(); return v }
}

// CHECK-LABEL: sil @$s4test10trivialTwoyyx_q_tr0_lF :
// CHECK:         builtin "sizeof"<T>
// CHECK:         builtin "ispod"<T>
// CHECK:       } // end sil function '$s4test10trivialTwoyyx_q_tr0_lF'
@_specialize(exported: false, kind: partial, where T: _Trivial(64))
public func trivialTwo<T, U>(_ t: T, _ u: U) { use(t); use(u) }

// CHECK-LABEL: sil @$s4test13trivialAnyTwoyyx_q_tr0_lF :
// CHECK:         builtin "ispod"<T>
// CHECK:       } // end sil function '$s4test13trivialAnyTwoyyx_q_tr0_lF'
@_specialize(exported: false, kind: partial, where T: _Trivial)
public func trivialAnyTwo<T, U>(_ t: T, _ u: U) { use(t); use(u) }

// CHECK-LABEL: sil @$s4test13refCountedTwoyyx_q_tr0_lF :
// CHECK:         builtin "canBeClass"<T>
// CHECK:         apply {{%[0-9]+}}<T>
// CHECK:       } // end sil function '$s4test13refCountedTwoyyx_q_tr0_lF'
@_specialize(exported: false, kind: partial, where T: _RefCountedObject)
public func refCountedTwo<T, U>(_ t: T, _ u: U) { use(t); use(u) }

// CHECK-LABEL: sil @$s4test13classBoundTwoyyx_q_tRlzCr0_lF :
// CHECK-NOT:     builtin "canBeClass"
// CHECK:         metatype $@thick Int.Type
// CHECK-NOT:     builtin "canBeClass"
// CHECK:       } // end sil function '$s4test13classBoundTwoyyx_q_tRlzCr0_lF'
@_specialize(exported: false, kind: partial, where U == Int)
public func classBoundTwo<T: AnyObject, U>(_ t: T, _ u: U) { use(t); use(u) }
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -parse-as-library -module-name test -emit-sil %s > /dev/null
