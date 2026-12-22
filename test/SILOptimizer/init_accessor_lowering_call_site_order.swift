// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Only the call sites in main.swift are emitted; the init accessor bodies live
// in a secondary file, so this checks RawSILInstLowering of `assign_or_init`
// independently of how the bodies are lowered.

// RUN: %target-swift-frontend -emit-sil -Onone -sil-verify-all \
// RUN:   -module-name m %t/Accessors.swift -primary-file %t/main.swift \
// RUN:   -Xllvm -sil-print-after=raw-sil-inst-lowering -o /dev/null 2>&1 \
// RUN:   | %FileCheck %s --check-prefixes=CHECK,ADDR

// RUN: %target-swift-frontend -emit-sil -Onone -sil-verify-all \
// RUN:   -enable-sil-opaque-values \
// RUN:   -module-name m %t/Accessors.swift -primary-file %t/main.swift \
// RUN:   -Xllvm -sil-print-after=raw-sil-inst-lowering -o /dev/null 2>&1 \
// RUN:   | %FileCheck %s --check-prefixes=CHECK,OV

// Opaque values, continuing through AddressLowering, which must turn the
// direct results back into `@out` arguments at the call site.
// RUN: %target-swift-frontend -emit-sil -Onone -sil-verify-all \
// RUN:   -enable-sil-opaque-values \
// RUN:   -module-name m %t/Accessors.swift -primary-file %t/main.swift \
// RUN:   -Xllvm -sil-print-after=address-lowering -o /dev/null 2>&1 \
// RUN:   | %FileCheck %s --check-prefix=AL

// In both modes, the `self` access is opened and every `initializes` field is
// projected, and destroyed if already initialized, before the init accessor
// is called. Under opaque values, the direct result is then stored into the
// field inside the same access. The result is split by the number of
// `initializes` properties, not by its type: `Two` (two properties) is
// destructured, `TupleOne` (one property of tuple type) is stored whole.

//--- Accessors.swift
final class Token {}

struct OneAccessing {
  var scale: Int
  var _x: Int
  var x: Int {
    @storageRestrictions(initializes: _x, accesses: scale)
    init { _x = newValue * scale }
    get { _x }
  }
}

struct Reinit {
  var _t: Token
  var other: Int
  var t: Token {
    @storageRestrictions(initializes: _t)
    init { _t = newValue }
    get { _t }
    set { _t = newValue }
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

struct TupleOne {
  var _p: (Int, String)
  var p: (Int, String) {
    @storageRestrictions(initializes: _p)
    init { _p = newValue }
    get { _p }
  }
}

//--- main.swift

// The `accesses` field is projected from the open `self` access.

// CHECK-LABEL: sil hidden {{.*}}@$s1m12OneAccessingV1vACSi_tcfC :
// CHECK:         [[FN:%.*]] = function_ref @$s1m12OneAccessingV1xSivi :
// CHECK-NEXT:    [[INIT:%.*]] = partial_apply [callee_guaranteed] [on_stack] [[FN]](
// CHECK-NEXT:    [[X:%.*]] = struct_element_addr [[ACCESS:%[0-9]+]], #OneAccessing._x
// CHECK-NEXT:    [[SCALE:%.*]] = struct_element_addr [[ACCESS]], #OneAccessing.scale
// ADDR-NEXT:     apply [[INIT]]([[X]], %0, [[SCALE]])
// OV-NEXT:       [[RESULT:%.*]] = apply [[INIT]](%0, [[SCALE]])
// OV-NEXT:       store [[RESULT]] to [trivial] [[X]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s1m12OneAccessingV1vACSi_tcfC'
extension OneAccessing {
  init(v: Int) {
    self.scale = 10
    self.x = v
  }
}

// Re-initialization ([assign=0]): `_t` is already initialized but `self` is
// not, so DI picks the init accessor, and the old value must be destroyed
// before the call.

// CHECK-LABEL: sil hidden {{.*}}@$s1m6ReinitV5first6secondAcA5TokenC_AGtcfC :
// CHECK:         [[FN:%.*]] = function_ref @$s1m6ReinitV1tAA5TokenCvi :
// CHECK-NEXT:    [[INIT:%.*]] = partial_apply [callee_guaranteed] [on_stack] [[FN]](
// CHECK:         [[T:%.*]] = struct_element_addr [[ACCESS:%[0-9]+]], #Reinit._t
// CHECK-NEXT:    destroy_addr [[T]]
// ADDR-NEXT:     apply [[INIT]]([[T]], {{%.*}})
// OV-NEXT:       [[RESULT:%.*]] = apply [[INIT]]({{%.*}})
// OV-NEXT:       store [[RESULT]] to [init] [[T]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s1m6ReinitV5first6secondAcA5TokenC_AGtcfC'
extension Reinit {
  init(first: Token, second: Token) {
    self._t = first
    self.t = second
    self.other = 0
  }
}

// Two `initializes`: under opaque values the result is a tuple, destructured
// into one store per field. (The first destructure_tuple splits `newValue`.)

// CHECK-LABEL: sil hidden {{.*}}@$s1m3TwoV1a1bACSi_SStcfC :
// CHECK:         [[FN:%.*]] = function_ref @$s1m3TwoV4bothSi_SStvi :
// CHECK-NEXT:    [[INIT:%.*]] = partial_apply [callee_guaranteed] [on_stack] [[FN]](
// CHECK-NEXT:    [[A:%.*]] = struct_element_addr [[ACCESS:%[0-9]+]], #Two._a
// CHECK-NEXT:    [[B:%.*]] = struct_element_addr [[ACCESS]], #Two._b
// CHECK-NEXT:    ([[NA:%.*]], [[NB:%.*]]) = destructure_tuple
// ADDR-NEXT:     apply [[INIT]]([[A]], [[B]], [[NA]], [[NB]])
// OV-NEXT:       [[RESULT:%.*]] = apply [[INIT]]([[NA]], [[NB]])
// OV-NEXT:       ([[RA:%.*]], [[RB:%.*]]) = destructure_tuple [[RESULT]]
// OV-NEXT:       store [[RA]] to [trivial] [[A]]
// OV-NEXT:       store [[RB]] to [init] [[B]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s1m3TwoV1a1bACSi_SStcfC'

// After AddressLowering: two `@out` temporaries, then a store into each field.

// AL-LABEL: sil hidden {{.*}}@$s1m3TwoV1a1bACSi_SStcfC :
// AL:         [[FN:%.*]] = function_ref @$s1m3TwoV4bothSi_SStvi :
// AL-NEXT:    [[INIT:%.*]] = partial_apply [callee_guaranteed] [on_stack] [[FN]](
// AL-NEXT:    [[A:%.*]] = struct_element_addr [[ACCESS:%[0-9]+]], #Two._a
// AL-NEXT:    [[B:%.*]] = struct_element_addr [[ACCESS]], #Two._b
// AL-NEXT:    ([[NA:%.*]], [[NB:%.*]]) = destructure_tuple
// AL-NEXT:    [[TA:%.*]] = alloc_stack $Int
// AL-NEXT:    [[TB:%.*]] = alloc_stack $String
// AL-NEXT:    apply [[INIT]]([[TA]], [[TB]], [[NA]], [[NB]])
// AL-NOT:     destructure_tuple
// AL:         store {{%.*}} to [trivial] [[A]]
// AL-NEXT:    store {{%.*}} to [init] [[B]]
// AL-NEXT:    end_access [[ACCESS]]
// AL-LABEL: } // end sil function '$s1m3TwoV1a1bACSi_SStcfC'
extension Two {
  init(a: Int, b: String) {
    self.both = (a, b)
  }
}

// One `initializes` of tuple type: the result is stored whole, not
// destructured. (The destructure_tuple before the call splits `newValue`.)

// CHECK-LABEL: sil hidden {{.*}}@$s1m8TupleOneV1pACSi_SSt_tcfC :
// CHECK:         [[FN:%.*]] = function_ref @$s1m8TupleOneV1pSi_SStvi :
// CHECK-NEXT:    [[INIT:%.*]] = partial_apply [callee_guaranteed] [on_stack] [[FN]](
// CHECK-NEXT:    [[P:%.*]] = struct_element_addr [[ACCESS:%[0-9]+]], #TupleOne._p
// CHECK-NEXT:    ([[N0:%.*]], [[N1:%.*]]) = destructure_tuple
// ADDR-NEXT:     apply [[INIT]]([[P]], [[N0]], [[N1]])
// OV-NEXT:       [[RESULT:%.*]] = apply [[INIT]]([[N0]], [[N1]])
// OV-NEXT:       store [[RESULT]] to [init] [[P]]
// CHECK-NEXT:    end_access [[ACCESS]]
// CHECK-LABEL: } // end sil function '$s1m8TupleOneV1pACSi_SSt_tcfC'
extension TupleOne {
  init(p: (Int, String)) {
    self.p = p
  }
}
