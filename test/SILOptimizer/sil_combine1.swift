// RUN: %target-swift-frontend %s -O -Xllvm -sil-print-types -emit-sil -solver-enable-promote-supertypes | %FileCheck %s
// RUN: %if swift_feature_OnceFunctions %{ %target-swift-frontend %s -O -emit-sil -sil-verify-all -solver-enable-promote-supertypes -enable-experimental-feature OnceFunctions -D ONCE_FUNCTIONS | %FileCheck %s --check-prefix=ONCE %}

func curry<T1, T2, T3, T4>(_ f: @escaping (T1, T2, T3) -> T4) -> (T1) -> (T2) -> (T3) -> T4 {
  return { x in { y in { z in f(x, y, z) } } }
}

public protocol P {
  func val() -> Int32
}

struct CP: P {
  let v: Int32

  func val() -> Int32 {
     return v
  }

  init(_ v: Int32) {
    self.v = v
  }
}

func compose(_ x: P, _ y: P, _ z: P) -> Int32 {
  return x.val() + y.val() + z.val()
}

// CHECK-LABEL: sil [noinline] @$s12sil_combine120test_compose_closures5Int32VyF : $@convention(thin) () -> Int32 {
// CHECK-NOT: open_existential_addr
// CHECK: [[VALUE:%.*]] = integer_literal $Builtin.Int32, 6
// CHECK: [[INT:%.*]] = struct $Int32 ([[VALUE]] : $Builtin.Int32)
// CHECK: return [[INT]]
@inline(never)
public func test_compose_closure() -> Int32 {
  // The coercions ensure we pick the solution that binds the generic parameters
  // of 'curry' to 'any P', and not 'CP'.
  let insult = curry(compose)(CP(1) as any P)(CP(2) as any P)
  let gs = insult(CP(3))
  return gs
}

// Same for the variant where the generic parameters are bound to 'CP'.

// CHECK-LABEL: sil [noinline] @$s12sil_combine122test_compose_closure_2s5Int32VyF : $@convention(thin) () -> Int32 {
// CHECK: [[VALUE:%.*]] = integer_literal $Builtin.Int32, 6
// CHECK: [[INT:%.*]] = struct $Int32 ([[VALUE]] : $Builtin.Int32)
// CHECK: return [[INT]]
@inline(never)
public func test_compose_closure_2() -> Int32 {
  // The coercions ensure we pick the solution that binds the generic parameters
  // of 'curry' to 'CP', and not 'any P'.
  let insult = curry(compose)(CP(1) as CP)(CP(2) as CP)
  let gs = insult(CP(3))
  return gs
}

// CHECK-LABEL: sil @$s12sil_combine122remove_partial_applies_3key5valueySDySSSiGSgz_SSSitF :
// CHECK-NOT:     partial_apply
// CHECK:       } // end sil function '$s12sil_combine122remove_partial_applies_3key5valueySDySSSiGSgz_SSSitF'
public func remove_partial_applies(_ dict: inout [String: Int]?, key: String, value: Int) {
  dict?[key, default: value] = value 
}

#if ONCE_FUNCTIONS
// An at-most-once closure that the modify accessor of a generic subscript calls
// on one path and drops on the other is wrapped in a re-abstraction thunk. Both
// closures are removed once the accessor is inlined, as they are for a plain
// closure.
public struct ReplacingWrapper<Value> {
  public var value: Value

  subscript(replacingIf condition: Bool, with newValue: @callable(once) () -> Value) -> Value {
    get { value }
    _modify {
      if condition {
        value = newValue()
      }
      yield &value
    }
  }
}

// ONCE-LABEL: sil @$s12sil_combine117modifyReplacingIfyyAA0D7WrapperVySiGz_SbSitF :
// ONCE-NOT:     partial_apply
// ONCE:       } // end sil function '$s12sil_combine117modifyReplacingIfyyAA0D7WrapperVySiGz_SbSitF'
public func modifyReplacingIf(_ wrapper: inout ReplacingWrapper<Int>, _ condition: Bool, _ x: Int) {
  wrapper[replacingIf: condition, with: { x }] += 1
}
#endif
// RUN: %target-swift-frontend -enable-sil-opaque-values %s -O -Xllvm -sil-print-types -emit-sil -solver-enable-promote-supertypes > /dev/null
