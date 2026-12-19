// RUN: %target-swift-frontend -Xllvm -sil-print-types -emit-silgen-ossa -o /dev/null -sil-verify-all -enable-sil-opaque-values -parse-stdlib -module-name Swift %s
// RUN: %target-swift-frontend -Xllvm -sil-print-types -emit-silgen -parse-stdlib -module-name Swift %s | %FileCheck %s

@_marker protocol Copyable {}
@_marker protocol Escapable {}

enum Optional<Wrapped: ~Copyable>: ~Copyable {
    case none
    case some(Wrapped)
}

extension Optional: Copyable where Wrapped: Copyable { }

func _diagnoseUnexpectedNilOptional(_filenameStart: Builtin.RawPointer,
                                    _filenameLength: Builtin.Word,
                                    _filenameIsASCII: Builtin.Int1,
                                    _line: Builtin.Word,
                                    _isImplicitUnwrap: Builtin.Int1) {
}

precedencegroup AssignmentPrecedence {}

struct NC: ~Copyable {
    borrowing func b() {}
    mutating func m() {}
    consuming func c() {}

    consuming func c2() -> NC { c2() }
    consuming func c3() -> NCAO { c3() }
}

struct NCAO: ~Copyable {
    var x: Any

    borrowing func b() {}
    mutating func m() {}
    consuming func c() {}

    consuming func c2() -> NC { c2() }
    consuming func c3() -> NCAO { c3() }
}

struct NCPair: ~Copyable {
    var first: NC? = .none
    var second: NCAO? = .none
}

func consumingSwitchSubject(nc: consuming NC?,
                            ncao: consuming NCAO?) {
    switch nc?.c2() {
    default:
      break
    }
    switch ncao?.c2() {
    default:
      break
    }
}

func consumingSwitchSubject2(nc: consuming NC?,
                             ncao: consuming NCAO?) {
    switch nc?.c3() {
    default:
      break
    }
    switch ncao?.c3() {
    default:
      break
    }
}

// CHECK-LABEL: sil {{.*}}@${{.*}}23consumingSwitchSubject3
func consumingSwitchSubject3(ncp: consuming NCPair) {
    // CHECK:   [[PAIR_ACCESS:%.*]] = begin_access [deinit] [unknown] {{.*}} : $*NCPair
    // CHECK:   [[PAIR_MARK:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[PAIR_ACCESS]]
    // CHECK:   [[FIELD:%.*]] = struct_element_addr [[PAIR_MARK]]
    // CHECK:   [[FIELD_ACCESS:%.*]] = begin_access [deinit] [static] [no_nested_conflict] [[FIELD]]
    // CHECK:   cond_br {{.*}}, [[SOME_BB:bb[0-9]+]], [[NONE_BB:bb[0-9]+]]
    // CHECK: [[SOME_BB]]:
    // CHECK:   [[PAYLOAD_ADDR:%.*]] = unchecked_inplace_enum_data_addr [[FIELD_ACCESS]]
    // CHECK:   [[PAYLOAD:%.*]] = load [take] [[PAYLOAD_ADDR]]
    // CHECK:   apply {{.*}}({{.*}}, [[PAYLOAD]]) : ${{.*}} (@owned NC)
    // CHECK-NOT: destroy_addr
    // CHECK-NOT: destroy_value
    // CHECK:   end_access [[FIELD_ACCESS]]
    // CHECK-NEXT: end_access [[PAIR_ACCESS]]
    // CHECK-NEXT: inject_enum_addr 
    // CHECK-NEXT: br 
    // CHECK: [[NONE_BB]]:
    // CHECK:   destroy_addr [[FIELD_ACCESS]]
    // CHECK-NEXT: end_access [[FIELD_ACCESS]]

    switch ncp.first?.c3() {
    default:
      break
    }
    switch ncp.second?.c3() {
    default:
      break
    }
}

class K {}

struct C {
    var k: K

    consuming func c() {}
}

// CHECK-LABEL: sil {{.*}}@${{.*}}22consumingCopyableChain
func consumingCopyableChain(c: consuming C?) {
    // CHECK:   [[BOX_ACCESS:%.*]] = begin_access [deinit] [unknown] {{.*}} : $*@moveOnly Optional<C>
    // CHECK:   [[BOX_MARK:%.*]] = mark_unresolved_non_copyable_value [assignable_but_not_consumable] [[BOX_ACCESS]]
    // CHECK:   [[UNWRAPPED:%.*]] = moveonlywrapper_to_copyable_addr [[BOX_MARK]]
    // CHECK:   [[OPT_ACCESS:%.*]] = begin_access [deinit] [static] [no_nested_conflict] [[UNWRAPPED]]
    // CHECK:   cond_br {{.*}}, [[SOME_BB:bb[0-9]+]], [[NONE_BB:bb[0-9]+]]
    // CHECK: [[SOME_BB]]:
    // CHECK:   [[PAYLOAD_ADDR:%.*]] = unchecked_inplace_enum_data_addr [[OPT_ACCESS]]
    // CHECK:   [[PAYLOAD:%.*]] = load [take] [[PAYLOAD_ADDR]]
    // CHECK:   apply {{.*}}([[PAYLOAD]]) : ${{.*}} (@owned C)
    // CHECK-NOT: destroy_addr
    // CHECK-NOT: destroy_value
    // CHECK:   end_access [[OPT_ACCESS]]
    // CHECK-NEXT: end_access [[BOX_ACCESS]]
    // CHECK-NOT: destroy_addr
    // CHECK-NOT: destroy_value
    // CHECK:   br
    // CHECK: [[NONE_BB]]:
    // CHECK:   destroy_addr [[OPT_ACCESS]]
    // CHECK-NEXT: end_access [[OPT_ACCESS]]

    c?.c()
}
