// RUN: %target-swift-emit-sil -sil-verify-all -module-name main %s | %FileCheck %s
// RUN: %target-swift-emit-sil -sil-verify-all -module-name main -enable-sil-opaque-values %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -O -sil-verify-all -module-name main -enable-sil-opaque-values %s -o /dev/null
// RUN: %target-swift-emit-silgen -module-name main -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=OV

// SILGen of init accessor bodies under SIL opaque values.
//
// Nothing in this file assigns through an init accessor, so only the
// accessor bodies are exercised, not their call sites.
//
// The CHECK lines pin the ABI that every init accessor must have once
// AddressLowering has run: each `initializes` property is an `@out` result
// and comes first in the entry block, each `accesses` property is an
// `@inout` argument, and the metatype comes last. They hold with and without
// opaque values, whatever form the body takes before AddressLowering.
//
// The OV lines check the raw SIL SILGen emits under opaque values, where the
// `initializes` results are direct. The function type is unchanged, but the
// `initializes` properties have no arguments. Each one gets a local slot
// (`alloc_stack` + `mark_uninitialized [out]`) that the body initializes. The
// epilog loads each slot and returns the values: one value for one
// property, a tuple for several, `()` for none. `accesses` properties stay
// `@inout` arguments.

protocol P {}
extension Int: P {}

struct Point {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { _x = newValue * scale }
    get { _x / scale }
    set { _x = newValue * scale }
  }
}

struct One {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
}

struct Two {
  var _a: Int
  var _b: String
  var both: (Int, String) {
    @storageRestrictions(initializes: _a, _b)
    init { (_a, _b) = newValue }
    get { (_a, _b) }
    set { (_a, _b) = newValue }
  }
}

struct Generic<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init { _value = newValue }
    get { _value }
    set { _value = newValue }
  }
}

struct Existential {
  var _p: any P
  var p: any P {
    @storageRestrictions(initializes: _p)
    init { _p = newValue }
    get { _p }
    set { _p = newValue }
  }
}

final class Container<T> {
  var count: Int
  var _items: [T]
  var items: [T] {
    @storageRestrictions(initializes: _items, accesses: count)
    init { count += newValue.count; _items = newValue }
    get { _items }
    set { _items = newValue }
  }
  init(items: [T]) {
    self.count = 0
    self._items = items
  }
}

struct CapturingClosure<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init {
      let make = { newValue }
      _value = make()
    }
    get { _value }
  }
}

struct BranchingInit {
  var _x: String
  var x: String {
    @storageRestrictions(initializes: _x)
    init {
      if newValue.isEmpty {
        _x = "empty"
      } else {
        _x = newValue
      }
    }
    get { _x }
  }
}

struct AccessesOnly {
  var x: Int
  var p: Int {
    @storageRestrictions(accesses: x)
    init { x = newValue }
    get { x }
    set { x = newValue }
  }
}

// CHECK-LABEL: sil hidden {{.*}}@$s4main5PointV1xSivi : $@convention(thin) (Int, @inout Int, @thin Point.Type) -> @out Int {
// CHECK:       bb0(%0 : $*Int, %1 : $Int, %2 : $*Int, %3 : $@thin Point.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main3OneV1xSivi : $@convention(thin) (Int, @thin One.Type) -> @out Int {
// CHECK:       bb0(%0 : $*Int, %1 : $Int, %2 : $@thin One.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main3TwoV4bothSi_SStvi : $@convention(thin) (Int, @owned String, @thin Two.Type) -> (@out Int, @out String) {
// CHECK:       bb0(%0 : $*Int, %1 : $*String, %2 : $Int, %3 : $String, %4 : $@thin Two.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main7GenericV5valuexvi : $@convention(thin) <T> (@in T, @thin Generic<T>.Type) -> @out T {
// CHECK:       bb0(%0 : $*T, %1 : $*T, %2 : $@thin Generic<T>.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main11ExistentialV1pAA1P_pvi : $@convention(thin) (@in any P, @thin Existential.Type) -> @out any P {
// CHECK:       bb0(%0 : $*any P, %1 : $*any P, %2 : $@thin Existential.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main9ContainerC5itemsSayxGvi : $@convention(thin) <T> (@owned Array<T>, @inout Int, @thick Container<T>.Type) -> @out Array<T> {
// CHECK:       bb0(%0 : $*Array<T>, %1 : $Array<T>, %2 : $*Int, %3 : $@thick Container<T>.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main16CapturingClosureV5valuexvi : $@convention(thin) <T> (@in T, @thin CapturingClosure<T>.Type) -> @out T {
// CHECK:       bb0(%0 : $*T, %1 : $*T, %2 : $@thin CapturingClosure<T>.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main13BranchingInitV1xSSvi : $@convention(thin) (@owned String, @thin BranchingInit.Type) -> @out String {
// CHECK:       bb0(%0 : $*String, %1 : $String, %2 : $@thin BranchingInit.Type):
// CHECK-LABEL: sil hidden {{.*}}@$s4main12AccessesOnlyV1pSivi : $@convention(thin) (Int, @inout Int, @thin AccessesOnly.Type) -> () {
// CHECK:       bb0(%0 : $Int, %1 : $*Int, %2 : $@thin AccessesOnly.Type):

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main5PointV1xSivi : $@convention(thin) (Int, @inout Int, @thin Point.Type) -> @out Int {
// OV:       bb0({{%[0-9]+}} : $Int, [[SCALE:%[0-9]+]] : $*Int, {{%[0-9]+}} : $@thin Point.Type):
// OV:         [[SLOT:%[0-9]+]] = alloc_stack $Int, var, name "_x"
// OV-NEXT:    [[OUT:%[0-9]+]] = mark_uninitialized [out] [[SLOT]]
// OV:         begin_access [read] [unknown] [[SCALE]]
// OV:         begin_access [modify] [unknown] [[OUT]]
// OV:         [[X:%[0-9]+]] = load [trivial] [[OUT]]
// OV-NEXT:    dealloc_stack [[SLOT]]
// OV:         return [[X]]
// OV-NEXT:  } // end sil function '$s4main5PointV1xSivi'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main3OneV1xSivi : $@convention(thin) (Int, @thin One.Type) -> @out Int {
// OV:       bb0({{%[0-9]+}} : $Int, {{%[0-9]+}} : $@thin One.Type):
// OV:         [[SLOT:%[0-9]+]] = alloc_stack $Int, var, name "_x"
// OV-NEXT:    [[OUT:%[0-9]+]] = mark_uninitialized [out] [[SLOT]]
// OV:         [[X:%[0-9]+]] = load [trivial] [[OUT]]
// OV-NEXT:    dealloc_stack [[SLOT]]
// OV:         return [[X]]
// OV-NEXT:  } // end sil function '$s4main3OneV1xSivi'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main3TwoV4bothSi_SStvi : $@convention(thin) (Int, @owned String, @thin Two.Type) -> (@out Int, @out String) {
// OV:       bb0({{%[0-9]+}} : $Int, {{%[0-9]+}} : @owned $String, {{%[0-9]+}} : $@thin Two.Type):
// OV:         [[A_SLOT:%[0-9]+]] = alloc_stack $Int, var, name "_a"
// OV-NEXT:    [[A_OUT:%[0-9]+]] = mark_uninitialized [out] [[A_SLOT]]
// OV-NEXT:    [[B_SLOT:%[0-9]+]] = alloc_stack $String, var, name "_b"
// OV-NEXT:    [[B_OUT:%[0-9]+]] = mark_uninitialized [out] [[B_SLOT]]
// OV:         [[A:%[0-9]+]] = load [trivial] [[A_OUT]]
// OV-NEXT:    [[B:%[0-9]+]] = load [take] [[B_OUT]]
// OV-NEXT:    [[RESULT:%[0-9]+]] = tuple ([[A]], [[B]])
// OV-NEXT:    dealloc_stack [[B_SLOT]]
// OV-NEXT:    dealloc_stack [[A_SLOT]]
// OV:         return [[RESULT]]
// OV-NEXT:  } // end sil function '$s4main3TwoV4bothSi_SStvi'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main7GenericV5valuexvi : $@convention(thin) <T> (@in T, @thin Generic<T>.Type) -> @out T {
// OV:       bb0({{%[0-9]+}} : @owned $T, {{%[0-9]+}} : $@thin Generic<T>.Type):
// OV:         [[SLOT:%[0-9]+]] = alloc_stack $T, var, name "_value"
// OV-NEXT:    [[OUT:%[0-9]+]] = mark_uninitialized [out] [[SLOT]]
// OV:         [[VALUE:%[0-9]+]] = load [take] [[OUT]]
// OV-NEXT:    dealloc_stack [[SLOT]]
// OV:         return [[VALUE]]
// OV-NEXT:  } // end sil function '$s4main7GenericV5valuexvi'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main9ContainerC5itemsSayxGvi : $@convention(thin) <T> (@owned Array<T>, @inout Int, @thick Container<T>.Type) -> @out Array<T> {
// OV:       bb0({{%[0-9]+}} : @owned $Array<T>, [[COUNT:%[0-9]+]] : $*Int, {{%[0-9]+}} : $@thick Container<T>.Type):
// OV:         [[SLOT:%[0-9]+]] = alloc_stack $Array<T>, var, name "_items"
// OV-NEXT:    [[OUT:%[0-9]+]] = mark_uninitialized [out] [[SLOT]]
// OV:         begin_access [modify] [unknown] [[COUNT]]
// OV:         [[ITEMS:%[0-9]+]] = load [take] [[OUT]]
// OV-NEXT:    dealloc_stack [[SLOT]]
// OV:         return [[ITEMS]]
// OV-NEXT:  } // end sil function '$s4main9ContainerC5itemsSayxGvi'

// Both branches fall into the epilog block, which loads the slot once.
// OV-LABEL: sil hidden [ossa] [opaque] @$s4main13BranchingInitV1xSSvi : $@convention(thin) (@owned String, @thin BranchingInit.Type) -> @out String {
// OV:         [[SLOT:%[0-9]+]] = alloc_stack $String, var, name "_x"
// OV-NEXT:    [[OUT:%[0-9]+]] = mark_uninitialized [out] [[SLOT]]
// OV:         br [[EPILOG:bb[0-9]+]]
// OV:         br [[EPILOG]]
// OV:       [[EPILOG]]:
// OV-NEXT:    [[X:%[0-9]+]] = load [take] [[OUT]]
// OV-NEXT:    dealloc_stack [[SLOT]]
// OV:         return [[X]]
// OV-NEXT:  } // end sil function '$s4main13BranchingInitV1xSSvi'

// With no `initializes` properties there is no slot, and the epilog returns ().
// OV-LABEL: sil hidden [ossa] [opaque] @$s4main12AccessesOnlyV1pSivi : $@convention(thin) (Int, @inout Int, @thin AccessesOnly.Type) -> () {
// OV:       bb0({{%[0-9]+}} : $Int, {{%[0-9]+}} : $*Int, {{%[0-9]+}} : $@thin AccessesOnly.Type):
// OV-NOT:     alloc_stack
// OV:         [[UNIT:%[0-9]+]] = tuple ()
// OV-NOT:     alloc_stack
// OV:         return [[UNIT]]
// OV-NEXT:  } // end sil function '$s4main12AccessesOnlyV1pSivi'
