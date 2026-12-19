// RUN: %target-swift-emit-silgen -module-name M -enable-library-evolution -package-name P %s | %FileCheck %s
// RUN: %target-swift-emit-sil -module-name M -enable-library-evolution -package-name P %s -o /dev/null

// Element conversion thunks for collection upcasts are lowered at the
// abstraction pattern of the runtime entrypoint's closure parameter, so they
// take their argument and return their result indirectly, regardless of the
// referencing function's resilience expansion.

public enum PublicKey: Hashable { case a }
package enum PackageKey: Hashable { case a }
public struct Resilient: Hashable { var x: Int }
class C {}

public protocol P {}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$s1M9PublicKeyOACTTv : $@convention(thin) (@in_guaranteed PublicKey) -> @out PublicKey {
func publicKey(_ d: [PublicKey: (P) -> Int]) -> [PublicKey: (P) -> Int?] {
  return d
}

// CHECK-LABEL: sil shared [transparent] [reabstraction_thunk] [ossa] @$s1M10PackageKeyOACTTv : $@convention(thin) (@in_guaranteed PackageKey) -> @out PackageKey {
func packageKey(_ d: [PackageKey: (P) -> Int]) -> [PackageKey: (P) -> Int?] {
  return d
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sSDy1M9ResilientVSixcGSDyACSiSgxcGlTTv : $@convention(thin) <T> (@in_guaranteed Dictionary<Resilient, (T) -> Int>) -> @out Dictionary<Resilient, (T) -> Optional<Int>> {
// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$s1M9ResilientVACTTv : $@convention(thin) (@in_guaranteed Resilient) -> @out Resilient {
func nestedGeneric<T>(_ a: [[Resilient: (T) -> Int]], _: T) -> [[Resilient: (T) -> Int?]] {
  return a
}

// Tuple elements are not exploded into separate parameters or results.

// CHECK-LABEL: sil hidden [ossa] @$s1M14tupleWithClassySaySiSgSic_AA1CCtGSayS2ic_AEtGF :
// CHECK:         [[THUNK:%.*]] = function_ref @$sS2ic_1M1CCtSiSgSic_ACtTTv :
// CHECK:         [[THICK:%.*]] = thin_to_thick_function [[THUNK]]
// CHECK:         [[SUBST:%.*]] = convert_function [[THICK]] to $@callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <((Int) -> Int, C), ((Int) -> Optional<Int>, C)>
// CHECK:         [[NOESC:%.*]] = convert_escape_to_noescape [not_guaranteed] [[SUBST]]
// CHECK:         apply {{%.*}}<((Int) -> Int, C), ((Int) -> Optional<Int>, C)>({{%.*}}, [[NOESC]])
// CHECK:       } // end sil function '$s1M14tupleWithClassySaySiSgSic_AA1CCtGSayS2ic_AEtGF'
func tupleWithClass(_ a: [((Int) -> Int, C)]) -> [((Int) -> Int?, C)] {
  return a
}

// CHECK-LABEL: sil shared [transparent] [reabstraction_thunk] [ossa] @$sS2ic_1M1CCtSiSgSic_ACtTTv : $@convention(thin) (@in_guaranteed (@callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <Int, Int>, C)) -> @out (@callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <Int, Optional<Int>>, C) {

// CHECK-LABEL: sil hidden [ossa] @$s1M18tupleWithResilientySaySiSgxc_AA0C0VtGSaySixc_AEtG_xtlF :
// CHECK:         [[THUNK:%.*]] = function_ref @$sSixc_1M9ResilientVtSiSgxc_ACtlTTv :
// CHECK:         [[THICK:%.*]] = partial_apply [callee_guaranteed] [[THUNK]]<T>()
// CHECK:         [[SUBST:%.*]] = convert_function [[THICK]]
// CHECK:         convert_escape_to_noescape [not_guaranteed] [[SUBST]]
// CHECK:       } // end sil function '$s1M18tupleWithResilientySaySiSgxc_AA0C0VtGSaySixc_AEtG_xtlF'
func tupleWithResilient<T>(_ a: [((T) -> Int, Resilient)], _: T) -> [((T) -> Int?, Resilient)] {
  return a
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sSixc_1M9ResilientVtSiSgxc_ACtlTTv : $@convention(thin) <T> (@in_guaranteed (@callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <T, Int>, Resilient)) -> @out (@callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <T, Optional<Int>>, Resilient) {

// The thunk's type is lowered independently of the referencing function's
// type expansion context.

public func make() -> some P { 0 }
extension Int: P {}

// CHECK-LABEL: sil [ossa] @$s1M12opaqueResultSayQrSgSicGyF :
// CHECK:         function_ref @$s1M4makeQryFQOyQo_SicACSgSicTTv : $@convention(thin) (@in_guaranteed @callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <Int, Int>) -> @out @callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <Int, Optional<Int>>
// CHECK:       } // end sil function '$s1M12opaqueResultSayQrSgSicGyF'
public func opaqueResult() -> [(Int) -> (some P)?] {
  let a = [{ (i: Int) in make() }]
  return a
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$s1M4makeQryFQOyQo_SicACSgSicTTv : $@convention(thin) (@in_guaranteed @callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <Int, @_opaqueReturnTypeOf("$s1M4makeQryF", 0) __>) -> @out @callee_guaranteed @substituted <τ_0_0, τ_0_1> (@in_guaranteed τ_0_0) -> @out τ_0_1 for <Int, Optional<@_opaqueReturnTypeOf("$s1M4makeQryF", 0) __>> {
