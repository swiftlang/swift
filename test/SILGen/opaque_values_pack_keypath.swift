// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// A key path root or value whose type contains a pack is passed to the key
// path intrinsics by address.

public struct S<each T> {
  var t: (repeat each T)
  var ints: [Int]
}

public struct Box<each T> {
  var t: (repeat each T)
}

public final class K<each T> {
  var v: Int = 0
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main10readStructyq_AA1SVyxxQp_QPG_s7KeyPathCyAEq_GtRvzr0_lF :
// CHECK:         [[ROOT:%.*]] = alloc_stack $S<repeat each T>
// CHECK:         [[GET:%.*]] = function_ref @swift_getAtKeyPath :
// CHECK:         apply [[GET]]<S<repeat each T>, V>([[ROOT]], {{%.*}})
// CHECK:         destroy_addr [[ROOT]]
// CHECK-LABEL: } // end sil function '$s4main10readStructyq_AA1SVyxxQp_QPG_s7KeyPathCyAEq_GtRvzr0_lF'
public func readStruct<each T, V>(_ s: S<repeat each T>, _ kp: KeyPath<S<repeat each T>, V>) -> V {
  s[keyPath: kp]
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main9readTupleyq_xxQp_t_s7KeyPathCyxxQp_tq_GtRvzr0_lF :
// CHECK:         [[ROOT:%.*]] = alloc_stack $(repeat each T)
// CHECK:         [[GET:%.*]] = function_ref @swift_getAtKeyPath :
// CHECK:         apply [[GET]]<(repeat each T), V>([[ROOT]], {{%.*}})
// CHECK-LABEL: } // end sil function '$s4main9readTupleyq_xxQp_t_s7KeyPathCyxxQp_tq_GtRvzr0_lF'
public func readTuple<each T, V>(_ t: (repeat each T), _ kp: KeyPath<(repeat each T), V>) -> V {
  t[keyPath: kp]
}

@dynamicMemberLookup
public struct AnimatablePack<each Item> {
  var item: (repeat each Item)

  // CHECK-LABEL: sil [ossa] [opaque] @$s4main14AnimatablePackV13dynamicMemberqd__s15WritableKeyPathCyxxQp_tqd__G_tcluig :
  // CHECK:         [[ROOT:%.*]] = alloc_stack $(repeat each Item)
  // CHECK:         [[GET:%.*]] = function_ref @swift_getAtKeyPath :
  // CHECK:         apply [[GET]]<(repeat each Item), V>([[ROOT]], {{%.*}})
  // CHECK-LABEL: } // end sil function '$s4main14AnimatablePackV13dynamicMemberqd__s15WritableKeyPathCyxxQp_tqd__G_tcluig'
  public subscript<V>(dynamicMember keyPath: WritableKeyPath<(repeat each Item), V>) -> V {
    get { item[keyPath: keyPath] }
    set { item[keyPath: keyPath] = newValue }
  }
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main14writePackValueyyq_z_s15WritableKeyPathCyq_AA3BoxVyxxQp_QPGGAGtRvzr0_lF :
// CHECK:         [[VALUE:%.*]] = alloc_stack $Box<repeat each T>
// CHECK:         [[SET:%.*]] = function_ref @swift_setAtWritableKeyPath :
// CHECK:         apply [[SET]]<R, Box<repeat each T>>({{%.*}}, {{%.*}}, [[VALUE]])
// CHECK-LABEL: } // end sil function '$s4main14writePackValueyyq_z_s15WritableKeyPathCyq_AA3BoxVyxxQp_QPGGAGtRvzr0_lF'
public func writePackValue<each T, R>(_ r: inout R, _ kp: WritableKeyPath<R, Box<repeat each T>>, _ v: Box<repeat each T>) {
  r[keyPath: kp] = v
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main14writeReferenceyyAA1KCyxxQp_QPG_s0C15WritableKeyPathCyAEq_Gq_tRvzr0_lF :
// CHECK:         [[ROOT:%.*]] = alloc_stack $K<repeat each T>
// CHECK:         [[SET:%.*]] = function_ref @swift_setAtReferenceWritableKeyPath :
// CHECK:         apply [[SET]]<K<repeat each T>, V>([[ROOT]], {{%.*}}, {{%.*}})
// CHECK-LABEL: } // end sil function '$s4main14writeReferenceyyAA1KCyxxQp_QPG_s0C15WritableKeyPathCyAEq_Gq_tRvzr0_lF'
public func writeReference<each T, V>(_ k: K<repeat each T>, _ kp: ReferenceWritableKeyPath<K<repeat each T>, V>, _ v: V) {
  k[keyPath: kp] = v
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main11readThroughySiAA1SVyxxQp_QPG_s7KeyPathCyAESaySiGGtRvzlF :
// CHECK:         [[ROOT:%.*]] = alloc_stack $S<repeat each T>
// CHECK:         [[GET:%.*]] = function_ref @swift_getAtKeyPath :
// CHECK:         apply [[GET]]<S<repeat each T>, Array<Int>>([[ROOT]], {{%.*}})
// CHECK-LABEL: } // end sil function '$s4main11readThroughySiAA1SVyxxQp_QPG_s7KeyPathCyAESaySiGGtRvzlF'
public func readThrough<each T>(_ s: S<repeat each T>, _ kp: KeyPath<S<repeat each T>, [Int]>) -> Int {
  s[keyPath: kp].count
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main13modifyThroughyyAA1SVyxxQp_QPGz_s15WritableKeyPathCyAESaySiGGtRvzlF :
// CHECK:       bb0([[ROOT:%.*]] : $*S<repeat each T>,
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[ROOT]]
// CHECK:         begin_apply {{%.*}}<S<repeat each T>, Array<Int>>([[ACCESS]], {{%.*}})
// CHECK-LABEL: } // end sil function '$s4main13modifyThroughyyAA1SVyxxQp_QPGz_s15WritableKeyPathCyAESaySiGGtRvzlF'
public func modifyThrough<each T>(_ s: inout S<repeat each T>, _ kp: WritableKeyPath<S<repeat each T>, [Int]>) {
  s[keyPath: kp].append(1)
}

// CHECK-LABEL: sil [ossa] [opaque] @$s4main7readAnyyypSgAA1SVyxxQp_QPG_s0C7KeyPathCtRvzlF :
// CHECK:         [[ROOT:%.*]] = alloc_stack $S<repeat each T>
// CHECK:         [[GET:%.*]] = function_ref @swift_getAtAnyKeyPath :
// CHECK:         apply [[GET]]<S<repeat each T>>([[ROOT]], {{%.*}})
// CHECK-LABEL: } // end sil function '$s4main7readAnyyypSgAA1SVyxxQp_QPG_s0C7KeyPathCtRvzlF'
public func readAny<each T>(_ s: S<repeat each T>, _ kp: AnyKeyPath) -> Any? {
  s[keyPath: kp]
}

// A root without a pack is still passed by value.
// CHECK-LABEL: sil [ossa] [opaque] @$s4main11readGenericyq_x_s7KeyPathCyxq_Gtr0_lF :
// CHECK-NOT:     alloc_stack
// CHECK:         [[GET:%.*]] = function_ref @swift_getAtKeyPath :
// CHECK-NOT:     alloc_stack
// CHECK:         apply [[GET]]<T, V>({{%.*}}, {{%.*}})
// CHECK-LABEL: } // end sil function '$s4main11readGenericyq_x_s7KeyPathCyxq_Gtr0_lF'
public func readGeneric<T, V>(_ t: T, _ kp: KeyPath<T, V>) -> V {
  t[keyPath: kp]
}

// The key path equality thunk passes each index the way its == takes it: a
// pack-free index by value and one containing a pack by address.

public struct Index<each T: Hashable>: Hashable {
  var t: (repeat each T)
  public static func == (a: Self, b: Self) -> Bool { true }
  public func hash(into h: inout Hasher) {}
}

public struct Indexed {
  public subscript<each T: Hashable>(i: Int, p: Index<repeat each T>) -> Int { 0 }
}

// CHECK-LABEL: sil shared [thunk] [ossa] [opaque] @$sSi4main5IndexVyxxQp_QPGRvzSHRzlTH :
// CHECK:       bb0({{%.*}} : $*(Int, Index<repeat each T>), {{%.*}} : $*(Int, Index<repeat each T>)):
// CHECK:         [[LHS_INT:%.*]] = load [trivial] {{%.*}} : $*Int
// CHECK:         [[RHS_INT:%.*]] = load [trivial] {{%.*}} : $*Int
// CHECK:         apply {{%.*}}<Int>([[LHS_INT]], [[RHS_INT]], {{%.*}})
// CHECK:         [[LHS_TMP:%.*]] = alloc_stack $Index<repeat each T>
// CHECK:         [[RHS_TMP:%.*]] = alloc_stack $Index<repeat each T>
// CHECK:         apply {{%.*}}<Index<repeat each T>>([[LHS_TMP]], [[RHS_TMP]], {{%.*}})
// CHECK-LABEL: } // end sil function '$sSi4main5IndexVyxxQp_QPGRvzSHRzlTH'
public func mixedIndices<each T: Hashable>(_ p: Index<repeat each T>) -> KeyPath<Indexed, Int> {
  \Indexed.[1, p]
}
