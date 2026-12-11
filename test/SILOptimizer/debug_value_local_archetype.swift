// RUN: %target-swift-frontend -emit-sil -O -parse-stdlib -module-name Test -enable-sil-opaque-values -sil-verify-all %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -Onone -parse-stdlib -module-name Test -enable-sil-opaque-values -Xllvm -sil-print-after=address-lowering %s -o /dev/null 2>&1 | %FileCheck %s

// AddressLowering rewrites `store %copy to [init] %x` of an opaque value into a
// `copy_addr`. It must not salvage the deleted store into a `debug_value` of
// the variable: `x` is already described by its alloc_stack, which is where the
// variable lives, and the salvaged `debug_value` would describe a second,
// different location for it (the source of the copy).
//
// The salvaged `debug_value` also breaks the verifier. Once `open` is inlined
// into `test`, the type of `x` contains a local (opened) archetype. A
// `debug_value` cannot describe such a variable, so SILCloner replaces it with
// `debug_value undef : $()`, while the alloc_stack keeps its type. The verifier
// then rejects the function: "Two variables with different type but same
// scope".

public protocol P {}

func mutate<T>(_: inout T) {}

// CHECK-LABEL: sil private {{.*}}@$s4Test4testyyAA1P_pF4openL_yyxAaCRzlF :
// CHECK:         [[X:%[0-9]+]] = alloc_stack {{.*}}var, name "x"
// CHECK-NOT:     debug_value {{.*}}name "x"
// CHECK:         copy_addr %0 to [init] [[X]]
// CHECK-LABEL: } // end sil function '$s4Test4testyyAA1P_pF4openL_yyxAaCRzlF'
public func test(_ e: any P) {
  @inline(__always) func open<B: P>(_ b: B) { var x = b; mutate(&x) }
  open(e)
}
