// RUN: %target-swift-frontend -O -module-name test -parse-as-library -emit-sil -sil-verify-all %s | %FileCheck %s

// Check that lowering a function type which contains a parameterized
// existential with concrete arguments, e.g. `() -> any P<Int, Int>`, results in
// the same SIL type as substituting the lowered generic type, e.g.
// `() -> any P<A, C>` with `A == Int, C == Int` (rdar://194705273).
// Otherwise the generic specializer creates `struct_extract`s with mismatching
// field types.

public protocol P<A, C> {
  associatedtype A
  associatedtype C
}

public struct S<A, C> {
  public var f: () -> any P<A, C>
  public init(_ f: @escaping () -> any P<A, C>) { self.f = f }
}

@inline(never)
public func generic<A, C>(_ s: S<A, C>) -> any P<A, C> {
  return s.f()
}

// CHECK-LABEL: sil shared [noinline] @$s4test7genericyAA1P_px1ARts_q_1CRtsXPAA1SVyxq_Gr0_lFSi_SiTg5 :
// CHECK:         [[F:%.*]] = struct_extract %1, #S.f
// CHECK:         apply [[F]](%0) : $@callee_guaranteed @substituted <τ_0_0, τ_0_1> () -> @out any P<τ_0_0, τ_0_1> for <Int, Int>
// CHECK:       } // end sil function '$s4test7genericyAA1P_px1ARts_q_1CRtsXPAA1SVyxq_Gr0_lFSi_SiTg5'
public func callInt(_ s: S<Int, Int>) -> any P<Int, Int> {
  return generic(s)
}

// CHECK-LABEL: sil shared [noinline] @$s4test7genericyAA1P_px1ARts_q_1CRtsXPAA1SVyxq_Gr0_lFSi_ytTg5 :
// CHECK:         [[F:%.*]] = struct_extract %1, #S.f
// CHECK:         apply [[F]](%0) : $@callee_guaranteed @substituted <τ_0_0, τ_0_1> () -> @out any P<τ_0_0, τ_0_1> for <Int, ()>
// CHECK:       } // end sil function '$s4test7genericyAA1P_px1ARts_q_1CRtsXPAA1SVyxq_Gr0_lFSi_ytTg5'
public func callVoid(_ s: S<Int, ()>) -> any P<Int, ()> {
  return generic(s)
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -module-name test -parse-as-library -emit-sil -sil-verify-all %s > /dev/null
