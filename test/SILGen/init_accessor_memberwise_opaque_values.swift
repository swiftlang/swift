// RUN: %target-swift-emit-sil -sil-verify-all -module-name main %s | %FileCheck %s --check-prefixes=CHECK,CHECK-FRAGILE
// RUN: %target-swift-emit-sil -sil-verify-all -module-name main -enable-library-evolution %s | %FileCheck %s --check-prefixes=CHECK,CHECK-RESILIENT
// RUN: %target-swift-emit-sil -sil-verify-all -module-name main -enable-sil-opaque-values %s | %FileCheck %s --check-prefixes=CHECK,CHECK-FRAGILE
// RUN: %target-swift-emit-sil -sil-verify-all -module-name main -enable-library-evolution -enable-sil-opaque-values %s | %FileCheck %s --check-prefixes=CHECK,CHECK-RESILIENT
// RUN: %target-swift-frontend -emit-sil -O -sil-verify-all -module-name main -enable-sil-opaque-values %s -o /dev/null
// RUN: %target-swift-emit-silgen -module-name main -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=OV

// Implicit memberwise initializers that apply init accessors directly
// (`emitApplyOfInitAccessor`), without going through `assign_or_init`.
//
// The CHECK lines only pin the memberwise initializer's ABI and the call to
// each init accessor. They hold with and without opaque values.
//
// The OV lines check the raw SIL SILGen emits under opaque values, where the
// init accessor returns the values of its `initializes` properties directly.
// The memberwise initializer passes no field addresses for them; it stores the
// result into the fields of its `self` temporary after the call, splitting a
// tuple with `destructure_tuple` when there are several. `accesses`
// properties are still passed as `@inout` field addresses.

public struct R {}

struct One {
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
}

struct WithAccesses {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { _x = newValue * scale }
    get { _x / scale }
  }
}

struct Two {
  var _a: Int
  var _b: String
  var both: (Int, String) {
    @storageRestrictions(initializes: _a, _b)
    init { (_a, _b) = newValue }
    get { (_a, _b) }
  }
}

struct Generic<T> {
  var _value: T
  var value: T {
    @storageRestrictions(initializes: _value)
    init { _value = newValue }
    get { _value }
  }
}

struct AccessesOnly {
  var x: Int
  var p: Int {
    @storageRestrictions(accesses: x)
    init { x = newValue }
    get { x }
  }
}

struct Defaulted {
  var _d: Int
  var d: Int = 7 {
    @storageRestrictions(initializes: _d)
    init { _d = newValue }
    get { _d }
  }
}

// `newValue` and the result are indirect under library evolution.
struct Resilient {
  var _y: R?
  var y: R? {
    @storageRestrictions(initializes: _y)
    init { _y = newValue }
    get { _y }
  }
}

// An init accessor property that isn't a parameter of the memberwise
// initializer: an initialized `private` property is excluded (SE-0502), so the
// initializer evaluates its initial value and passes that to the init accessor.
struct Excluded {
  var y: Int
  private var _x: Int
  private var x: Int = 5 {
    @storageRestrictions(initializes: _x)
    init { _x = newValue }
    get { _x }
  }
}

_ = One.init
_ = WithAccesses.init
_ = Two.init
_ = Generic<String>.init
_ = AccessesOnly.init
_ = Defaulted.init(d:)
_ = Resilient.init(y:)
_ = Excluded.init(y:)

// CHECK-LABEL: sil hidden {{.*}}@$s4main3OneV1xACSi_tcfC : $@convention(method) (Int, @thin One.Type) -> One {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main3OneV1xSivi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-LABEL: sil hidden {{.*}}@$s4main12WithAccessesV5scale1xACSi_SitcfC : $@convention(method) (Int, Int, @thin WithAccesses.Type) -> WithAccesses {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main12WithAccessesV1xSivi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-LABEL: sil hidden {{.*}}@$s4main3TwoV4bothACSi_SSt_tcfC : $@convention(method) (Int, @owned String, @thin Two.Type) -> @owned Two {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main3TwoV4bothSi_SStvi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-LABEL: sil hidden {{.*}}@$s4main7GenericV5valueACyxGx_tcfC : $@convention(method) <T> (@in T, @thin Generic<T>.Type) -> @out Generic<T> {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main7GenericV5valuexvi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-LABEL: sil hidden {{.*}}@$s4main12AccessesOnlyV1x1pACSi_SitcfC : $@convention(method) (Int, Int, @thin AccessesOnly.Type) -> AccessesOnly {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main12AccessesOnlyV1pSivi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-LABEL: sil hidden {{.*}}@$s4main9DefaultedV1dACSi_tcfC : $@convention(method) (Int, @thin Defaulted.Type) -> Defaulted {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main9DefaultedV1dSivi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-FRAGILE-LABEL: sil hidden {{.*}}@$s4main9ResilientV1yAcA1RVSg_tcfC : $@convention(method) (Optional<R>, @thin Resilient.Type) -> Resilient {
// CHECK-FRAGILE:         [[INIT:%.*]] = function_ref @$s4main9ResilientV1yAA1RVSgvi :
// CHECK-FRAGILE:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-RESILIENT-LABEL: sil hidden {{.*}}@$s4main9ResilientV1yAcA1RVSg_tcfC : $@convention(method) (@in Optional<R>, @thin Resilient.Type) -> @out Resilient {
// CHECK-RESILIENT:         [[INIT:%.*]] = function_ref @$s4main9ResilientV1yAA1RVSgvi :
// CHECK-RESILIENT:         apply [[INIT]]{{(<.*>)?}}(
// CHECK-LABEL: sil hidden {{.*}}@$s4main8ExcludedV1yACSi_tcfC : $@convention(method) (Int, @thin Excluded.Type) -> Excluded {
// CHECK:         [[INIT:%.*]] = function_ref @$s4main8ExcludedV1x{{.*}}Sivi :
// CHECK:         apply [[INIT]]{{(<.*>)?}}(

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main3OneV1xACSi_tcfC : $@convention(method) (Int, @thin One.Type) -> One {
// OV:       bb0([[NEW:%[0-9]+]] : $Int,
// OV:         [[SELF:%[0-9]+]] = alloc_stack $One
// OV:         [[INIT:%[0-9]+]] = function_ref @$s4main3OneV1xSivi :
// OV:         [[X_ADDR:%[0-9]+]] = struct_element_addr [[SELF]], #One._x
// OV:         [[X:%[0-9]+]] = apply [[INIT]]([[NEW]], {{%[0-9]+}}) : $@convention(thin) (Int, @thin One.Type) -> @out Int
// OV-NEXT:    store [[X]] to [trivial] [[X_ADDR]]
// OV-NEXT:    [[RESULT:%[0-9]+]] = load [trivial] [[SELF]]
// OV:         return [[RESULT]]
// OV-NEXT:  } // end sil function '$s4main3OneV1xACSi_tcfC'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main12WithAccessesV5scale1xACSi_SitcfC :
// OV:       bb0({{%[0-9]+}} : $Int, [[NEW:%[0-9]+]] : $Int,
// OV:         [[SELF:%[0-9]+]] = alloc_stack $WithAccesses
// OV:         [[INIT:%[0-9]+]] = function_ref @$s4main12WithAccessesV1xSivi :
// OV:         [[X_ADDR:%[0-9]+]] = struct_element_addr [[SELF]], #WithAccesses._x
// OV:         [[SCALE_ADDR:%[0-9]+]] = struct_element_addr [[SELF]], #WithAccesses.scale
// OV:         [[X:%[0-9]+]] = apply [[INIT]]([[NEW]], [[SCALE_ADDR]], {{%[0-9]+}}) : $@convention(thin) (Int, @inout Int, @thin WithAccesses.Type) -> @out Int
// OV-NEXT:    store [[X]] to [trivial] [[X_ADDR]]
// OV:       } // end sil function '$s4main12WithAccessesV5scale1xACSi_SitcfC'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main3TwoV4bothACSi_SSt_tcfC :
// OV:         [[SELF:%[0-9]+]] = alloc_stack $Two
// OV:         [[A_ADDR:%[0-9]+]] = struct_element_addr [[SELF]], #Two._a
// OV-NEXT:    [[B_ADDR:%[0-9]+]] = struct_element_addr [[SELF]], #Two._b
// OV:         [[BOTH:%[0-9]+]] = apply {{%[0-9]+}}({{%[0-9]+}}, {{%[0-9]+}}, {{%[0-9]+}}) : $@convention(thin) (Int, @owned String, @thin Two.Type) -> (@out Int, @out String)
// OV-NEXT:    ([[A:%[0-9]+]], [[B:%[0-9]+]]) = destructure_tuple [[BOTH]]
// OV-NEXT:    store [[A]] to [trivial] [[A_ADDR]]
// OV-NEXT:    store [[B]] to [init] [[B_ADDR]]
// OV-NEXT:    load [take] [[SELF]]
// OV:       } // end sil function '$s4main3TwoV4bothACSi_SSt_tcfC'

// OV-LABEL: sil hidden [ossa] [opaque] @$s4main7GenericV5valueACyxGx_tcfC :
// OV:       bb0([[NEW:%[0-9]+]] : @owned $T,
// OV:         [[SELF:%[0-9]+]] = alloc_stack $Generic<T>
// OV:         [[VALUE_ADDR:%[0-9]+]] = struct_element_addr [[SELF]], #Generic._value
// OV:         [[VALUE:%[0-9]+]] = apply {{%[0-9]+}}<T>([[NEW]], {{%[0-9]+}})
// OV-NEXT:    store [[VALUE]] to [init] [[VALUE_ADDR]]
// OV-NEXT:    load [take] [[SELF]]
// OV:       } // end sil function '$s4main7GenericV5valueACyxGx_tcfC'

// No `initializes` properties: the init accessor returns (), and nothing is
// stored after the call.
// OV-LABEL: sil hidden [ossa] [opaque] @$s4main12AccessesOnlyV1x1pACSi_SitcfC :
// OV:         apply {{%[0-9]+}}({{%[0-9]+}}, {{%[0-9]+}}, {{%[0-9]+}}) : $@convention(thin) (Int, @inout Int, @thin AccessesOnly.Type) -> ()
// OV-NEXT:    load [trivial]
// OV:       } // end sil function '$s4main12AccessesOnlyV1x1pACSi_SitcfC'

// The initial value is evaluated by the memberwise initializer itself.
// OV-LABEL: sil hidden [ossa] [opaque] @$s4main8ExcludedV1yACSi_tcfC :
// OV:         [[INIT:%[0-9]+]] = function_ref @$s4main8ExcludedV1x{{.*}}Sivi :
// OV-NEXT:    [[X_ADDR:%[0-9]+]] = struct_element_addr {{%[0-9]+}}, #Excluded._x
// OV:         [[X:%[0-9]+]] = apply [[INIT]]({{%[0-9]+}}, {{%[0-9]+}}) : $@convention(thin) (Int, @thin Excluded.Type) -> @out Int
// OV-NEXT:    store [[X]] to [trivial] [[X_ADDR]]
// OV:       } // end sil function '$s4main8ExcludedV1yACSi_tcfC'

