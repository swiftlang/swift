// RUN: %target-swift-frontend -O -module-name test -emit-sil -sil-verify-all %s | %FileCheck %s
// RUN: %target-swift-frontend -Osize -module-name test -emit-sil -sil-verify-all %s | %FileCheck %s

// https://github.com/swiftlang/swift/issues/92422
// When SILCombine propagates the sole conforming type of a protocol that
// suppresses Copyable, the existential it opens must not imply Copyable, which
// is not one of its conformances.

protocol P: ~Copyable {
  func f() -> Int
}

struct NC: ~Copyable, P {
  func f() -> Int { 1 }
}

// The sole conforming type is not Copyable: the call is devirtualized.
// CHECK-LABEL: sil hidden [noinline] @$s4test6borrowySiAA1P_pRi_s_XPF :
// CHECK-NOT:     witness_method
// CHECK:         integer_literal $Builtin.Int64, 1
// CHECK:       } // end sil function '$s4test6borrowySiAA1P_pRi_s_XPF'
@inline(never)
func borrow(_ b: borrowing any P & ~Copyable) -> Int {
  b.f()
}

public func test() -> Int {
  borrow(NC())
}

protocol Q: ~Copyable {
  func g() -> Int
}

struct C: Q {
  func g() -> Int { 2 }
}

// The sole conforming type is Copyable: the call is devirtualized.
// CHECK-LABEL: sil hidden [noinline] @$s4test7borrowQySiAA1Q_pRi_s_XPF :
// CHECK-NOT:     witness_method
// CHECK:         integer_literal $Builtin.Int64, 2
// CHECK:       } // end sil function '$s4test7borrowQySiAA1Q_pRi_s_XPF'
@inline(never)
func borrowQ(_ b: borrowing any Q & ~Copyable) -> Int {
  b.g()
}

public func testQ() -> Int {
  borrowQ(C())
}
