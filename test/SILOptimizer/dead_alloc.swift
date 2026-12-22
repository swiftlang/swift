// RUN: %target-swift-frontend -O -emit-sil -parse-as-library -sil-verify-all -Xllvm -sil-print-transform-blocks=false %s | %FileCheck %s

// REQUIRES: swift_stdlib_no_asserts,optimized_stdlib

// String literals are not completely constant folded in SIL for ptrsize=32 which fails `deadClassInstance()`.
// This is no problem as LLVM can complete the constant folding.
// UNSUPPORTED: PTRSIZE=32

protocol E {
  func f() -> Bool
}

protocol P {
  associatedtype A = Int
}

public struct X : P, E {
  func f() -> Bool { return true }
}

func g<T : P>(_ x : T) -> Bool {
  if let y = x as? E { return y.f() }
  return false
}

// Check that this function can be completely constant folded and no alloc_stack remains.
// Note: the debug_value from "x" is duplicated but only the last one is kept by
// LLVM's RemoveRedundantDbgInstrs.

// CHECK-LABEL: sil @$s10dead_alloc0A10AllocStackySbAA1XVF :
// CHECK:         debug_value %0, let, name "x", argno 1
// CHECK-NEXT:    debug_value {{.*}}, let, name "x", argno 1
// CHECK-NEXT:    debug_value {{.*}}, let, name "x", argno 1
// CHECK-NEXT:    debug_value {{.*}}, let, name "y"
// CHECK-NEXT:    debug_value {{.*}}, let, name "self", argno 1
// CHECK-NEXT:    %6 = integer_literal
// CHECK-NEXT:    %7 = struct
// CHECK-NEXT:    return %7
// CHECK-NEXT:  } // end sil function '$s10dead_alloc0A10AllocStackySbAA1XVF'
public func deadAllocStack(_ x: X) -> Bool {
  return g(x)
}

public class C<T> {
    let x: String = "123"
}

// CHECK-LABEL: sil @$s10dead_alloc0A13ClassInstanceyyF :
// CHECK:       bb0:
// CHECK-NEXT:    tuple
// CHECK-NEXT:    return
// CHECK-NEXT:  } // end sil function '$s10dead_alloc0A13ClassInstanceyyF'
public func deadClassInstance() {
    let _ = C<Int>()
}

// CHECK-LABEL: sil @$s10dead_alloc0A13ManagedBufferyyF :
// CHECK:       bb0:
// CHECK-NEXT:    tuple
// CHECK-NEXT:    return
// CHECK-NEXT:  } // end sil function '$s10dead_alloc0A13ManagedBufferyyF'
public func deadManagedBuffer() -> () {
  _ = ManagedBuffer<Void, Void>.create(minimumCapacity: 1, makingHeaderWith: { _ in () })
}

// Check that the compiler doesn't crash

struct NC<T: ~Copyable>: ~Copyable {
  var t: T? = nil

  mutating func take() -> T {
    let x = consume t
    self = .init()
    return x!
  }
}

func call<R>(_ c: () -> R) -> R {
  return c()
}

public func foo<T>(_ t: consuming T) -> T {
  var nc = NC(t: t)
  return call {
    return nc.take()
  }
}

public func test(_ t: ()) -> () {
  return foo(())
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -O -emit-sil -parse-as-library -sil-verify-all -Xllvm -sil-print-transform-blocks=false %s > /dev/null
