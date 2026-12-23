// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values %s | %FileCheck %s --check-prefix=OV
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types %s | %FileCheck %s --check-prefix=ADDR
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values %s -o /dev/null

// An `unconditional_checked_cast` forwards ownership from its operand. A
// trivial operand has no ownership, but when the result type is nontrivial the
// cast can produce a new owned value, so it must forward `owned`. If it
// forwards `none`, SILGen registers no cleanup for the result and nothing
// destroys it. AddressLowering then rewrites the result into an `alloc_stack`
// that is still initialized at its `dealloc_stack`, which the memory lifetime
// verifier rejects. The -emit-sil RUN line is the end-to-end check: it aborts
// in the verifier (asserts builds) if the cast ever forwards `none` again.

func use<T>(_ t: T) {}

protocol P {}
struct X: P {}

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}ToGeneric{{.*}} :
// OV:         [[CAST:%.*]] = unconditional_checked_cast Int in %0 : $Int to T, forwarding: @owned
// OV:         apply {{%.*}}<T>([[CAST]])
// OV:         destroy_value [[CAST]] : $T
// OV-LABEL: } // end sil function '$s{{.*}}ToGeneric{{.*}}'

// ADDR-LABEL: sil hidden [ossa] @$s{{.*}}ToGeneric{{.*}} :
// ADDR:         unconditional_checked_cast_addr Int in {{%.*}} : $*Int to T in [[BUF:%.*]] : $*T
// ADDR:         destroy_addr [[BUF]] : $*T
// ADDR-LABEL: } // end sil function '$s{{.*}}ToGeneric{{.*}}'
func trivialToGeneric<T>(_ x: Int, _: T.Type) {
  use(x as! T)
}

// OV-LABEL: sil hidden [ossa] [opaque] @$s{{.*}}ToExistential{{.*}} :
// OV:         [[CAST:%.*]] = unconditional_checked_cast X in %0 : $X to any P, forwarding: @owned
// OV:         apply {{%.*}}<any P>([[CAST]])
// OV:         destroy_value [[CAST]] : $any P
// OV-LABEL: } // end sil function '$s{{.*}}ToExistential{{.*}}'

// ADDR-LABEL: sil hidden [ossa] @$s{{.*}}ToExistential{{.*}} :
// ADDR:         unconditional_checked_cast_addr X in {{%.*}} : $*X to any P in [[BUF:%.*]] : $*any P
// ADDR:         destroy_addr [[BUF]] : $*any P
// ADDR-LABEL: } // end sil function '$s{{.*}}ToExistential{{.*}}'
func trivialToExistential(_ x: X) {
  use(x as! any P)
}
