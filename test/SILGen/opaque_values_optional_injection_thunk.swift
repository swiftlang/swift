// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=OV
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types %s | %FileCheck %s --check-prefix=ADDR
// RUN: %target-swift-emit-sil -sil-verify-all -Xllvm -sil-print-types -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=LOWERED

// A reabstraction thunk that wraps its argument in an Optional must not
// aggregate a borrowed address-only value: with opaque values, forwarding a
// guaranteed address-only value into a new enum is not allowed (see "Forwarding
// Address-Only Values" in docs/SIL/Ownership.md), so the payload is copied
// first and the enum owns the copy.

func takesOptionalAny(_ x: Any?) -> Int { return 0 }

// `Any` is address-only.
//
// OV-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] [opaque] @$sypSgSiIegnd_ypSiIegnd_TR :
// OV:       bb0(%0 : @guaranteed $Any, %1 : @guaranteed $@callee_guaranteed (@in_guaranteed Optional<Any>) -> Int):
// OV-NEXT:    [[COPY:%.*]] = copy_value %0 : $Any
// OV-NEXT:    [[ENUM:%.*]] = enum $Optional<Any>, #Optional.some!enumelt, [[COPY]] : $Any
// OV-NEXT:    [[BORROW:%.*]] = begin_borrow [[ENUM]] : $Optional<Any>
// OV-NEXT:    apply %1([[BORROW]])
// OV-NEXT:    end_borrow [[BORROW]] : $Optional<Any>
// OV-NEXT:    destroy_value [[ENUM]] : $Optional<Any>
//
// Without opaque values the payload is copied into the Optional's buffer.
//
// ADDR-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] @$sypSgSiIegnd_ypSiIegnd_TR :
// ADDR:         init_enum_data_addr
// ADDR:         copy_addr %0 to [init]
// ADDR:         inject_enum_addr
//
// After AddressLowering, the copy goes straight into the Optional's payload.
//
// LOWERED-LABEL: sil shared [transparent] [reabstraction_thunk] @$sypSgSiIegnd_ypSiIegnd_TR :
// LOWERED:         [[OPT:%.*]] = alloc_stack $Optional<Any>
// LOWERED-NEXT:    [[PAYLOAD:%.*]] = init_enum_data_addr [[OPT]] : $*Optional<Any>, #Optional.some!enumelt
// LOWERED-NEXT:    copy_addr %0 to [init] [[PAYLOAD]] : $*Any
// LOWERED-NEXT:    inject_enum_addr [[OPT]] : $*Optional<Any>, #Optional.some!enumelt
// LOWERED-NEXT:    apply %1([[OPT]])
// LOWERED-NEXT:    destroy_addr [[OPT]] : $*Optional<Any>
// LOWERED-NEXT:    dealloc_stack [[OPT]] : $*Optional<Any>
func convertAny() -> (Any) -> Int {
  return takesOptionalAny
}

func takesOptionalGeneric<T>(_ x: T?) -> Int { return 0 }

// A generic `T` is address-only too.
//
// OV-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] [opaque] @$sxSgSiIegnd_xSiIegnd_lTR :
// OV:       bb0(%0 : @guaranteed $T, %1 : @guaranteed $@callee_guaranteed (@in_guaranteed Optional<T>) -> Int):
// OV-NEXT:    [[GCOPY:%.*]] = copy_value %0 : $T
// OV-NEXT:    [[GENUM:%.*]] = enum $Optional<T>, #Optional.some!enumelt, [[GCOPY]] : $T
// OV-NEXT:    [[GBORROW:%.*]] = begin_borrow [[GENUM]] : $Optional<T>
// OV-NEXT:    apply %1([[GBORROW]])
// OV-NEXT:    end_borrow [[GBORROW]] : $Optional<T>
// OV-NEXT:    destroy_value [[GENUM]] : $Optional<T>
//
// LOWERED-LABEL: sil shared [transparent] [reabstraction_thunk] @$sxSgSiIegnd_xSiIegnd_lTR :
// LOWERED:         [[GOPT:%.*]] = alloc_stack $Optional<T>
// LOWERED-NEXT:    [[GPAYLOAD:%.*]] = init_enum_data_addr [[GOPT]] : $*Optional<T>, #Optional.some!enumelt
// LOWERED-NEXT:    copy_addr %0 to [init] [[GPAYLOAD]] : $*T
func convertGeneric<T>(_: T.Type) -> (T) -> Int {
  return takesOptionalGeneric
}

func makeAny() -> Any { return 1 }

// A payload that is already owned is wrapped as is, without an extra copy.
//
// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}9wrapFresh{{.*}} :
// OV:         [[FRESH:%.*]] = apply {{%.*}}() : $@convention(thin) () -> @out Any
// OV-NEXT:    enum $Optional<Any>, #Optional.some!enumelt, [[FRESH]] : $Any
func wrapFresh() -> Any? {
  return makeAny()
}
