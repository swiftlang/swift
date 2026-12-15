// RUN: %target-swift-frontend -O -emit-sil -sil-verify-all -module-name test %s | %FileCheck %s

// Regression test for rdar://194639729
//
// Without loop unrolling, PackTypeElimination cannot eliminate the
// open_pack_element, so this exercises the verifier's lanewise check of
// pack element types against the lowered pack.
// RUN: %target-swift-frontend -O -emit-sil -sil-verify-all -module-name test %s -Xllvm -sil-disable-pass=loop-unroll -o /dev/null

// The opaque result type must not reach IRGen.
// RUN: %target-swift-frontend -O -emit-ir -module-name test %s -o /dev/null
// RUN: %target-swift-frontend -O -emit-ir -enable-library-evolution -module-name test %s -o /dev/null

// When a function iterating over a pack is specialized with a pack element
// whose associated type is an opaque result type, the element archetypes
// substitute to the opaque type, while the lowered types in the function
// (e.g. the tuple of handles) use its underlying type. Make sure the opaque
// type is looked through when the element archetypes are eliminated.

protocol Handle {
  func invalidate()
}

protocol Prerequisite {
  associatedtype H: Handle
  func execute() -> H?
}

@_silgen_name("sink")
func sink(_ value: Int)

struct ConcreteHandle: Handle {
  let value: Int
  func invalidate() { sink(value) }
}

struct OpaquePrerequisite: Prerequisite {
  func execute() -> (some Handle)? { ConcreteHandle(value: 1) }
}

struct ConcretePrerequisite: Prerequisite {
  func execute() -> ConcreteHandle? { ConcreteHandle(value: 2) }
}

@inline(never)
func invalidateAll<each P: Prerequisite>(_ prerequisites: repeat each P) {
  let handles = (repeat (each prerequisites).execute())
  for case .some(let handle) in repeat each handles {
    handle.invalidate()
  }
}

// CHECK-LABEL: sil shared [noinline] @$s4test13invalidateAllyyxxQpRvzAA12PrerequisiteRzlFAA06OpaqueD0V_AA08ConcreteD0VQP_Tg5{{.*}} : $@convention(thin) () -> () {
// CHECK-NOT:     @_opaqueReturnTypeOf
// CHECK-NOT:     open_pack_element
// CHECK:         [[SINK:%[0-9]+]] = function_ref @sink
// CHECK:         apply [[SINK]]
// CHECK:         apply [[SINK]]
// CHECK-NOT:     @_opaqueReturnTypeOf
// CHECK-LABEL: } // end sil function '$s4test13invalidateAllyyxxQpRvzAA12PrerequisiteRzlFAA06OpaqueD0V_AA08ConcreteD0VQP_Tg5{{.*}}'
public func testHeterogeneous() {
  invalidateAll(OpaquePrerequisite(), ConcretePrerequisite())
}

// CHECK-LABEL: sil shared [noinline] @$s4test13invalidateAllyyxxQpRvzAA12PrerequisiteRzlFAA06OpaqueD0V_AEQP_Tg5{{.*}} : $@convention(thin) () -> () {
// CHECK-NOT:     @_opaqueReturnTypeOf
// CHECK-NOT:     open_pack_element
// CHECK:         [[SINK:%[0-9]+]] = function_ref @sink
// CHECK:         apply [[SINK]]
// CHECK:         apply [[SINK]]
// CHECK-NOT:     @_opaqueReturnTypeOf
// CHECK-LABEL: } // end sil function '$s4test13invalidateAllyyxxQpRvzAA12PrerequisiteRzlFAA06OpaqueD0V_AEQP_Tg5{{.*}}'
public func testHomogeneous() {
  invalidateAll(OpaquePrerequisite(), OpaquePrerequisite())
}

// A non-optional opaque element, iterated directly.

protocol Producer {
  associatedtype H: Handle
  func make() -> H
}

struct OpaqueProducer: Producer {
  func make() -> some Handle { ConcreteHandle(value: 3) }
}

@inline(never)
func invalidateProduced<each P: Producer>(_ producers: repeat each P) {
  let handles = (repeat (each producers).make())
  for handle in repeat each handles {
    handle.invalidate()
  }
}

// CHECK-LABEL: sil shared [noinline] @$s4test18invalidateProducedyyxxQpRvzAA8ProducerRzlFAA06OpaqueD0V_QP_Tg5{{.*}} : $@convention(thin) () -> () {
// CHECK-NOT:     @_opaqueReturnTypeOf
// CHECK:         [[SINK:%[0-9]+]] = function_ref @sink
// CHECK:         apply [[SINK]]
// CHECK-LABEL: } // end sil function '$s4test18invalidateProducedyyxxQpRvzAA8ProducerRzlFAA06OpaqueD0V_QP_Tg5{{.*}}'
public func testNonOptional() {
  invalidateProduced(OpaqueProducer())
}
