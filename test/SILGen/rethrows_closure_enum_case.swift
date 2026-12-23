// RUN: %target-swift-emit-silgen -module-name test %s | %FileCheck %s

// A closure passed to a rethrowing function that constructs an enum case with
// multiple associated values must not cause the enclosing call to be treated
// as non-throwing.

enum Op {
  case pair(x: Int, y: Int)
}

func sink(_: Op) {}

func untypedOuter<R>(_ body: () throws -> R) rethrows -> R { try body() }

func typedOuter<R, E: Error>(_ body: () throws(E) -> R) throws(E) -> R {
  try body()
}

// CHECK-LABEL: sil hidden [ossa] @$s4test11callUntypedyyyyKXEKF
// CHECK-NOT: unreachable
// CHECK: } // end sil function '$s4test11callUntypedyyyyKXEKF'
func callUntyped(_ perform: () throws -> Void) rethrows {
  try untypedOuter {
    sink(.pair(x: 1, y: 2))
    try perform()
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test9callTypedyyyyKXEKF
// CHECK-NOT: unreachable
// CHECK: } // end sil function '$s4test9callTypedyyyyKXEKF'
func callTyped(_ perform: () throws -> Void) rethrows {
  try typedOuter {
    sink(.pair(x: 1, y: 2))
    try perform()
  }
}

// CHECK-LABEL: sil hidden [ossa] @$s4test23callTemporaryAllocationyyyyKXEKF
// CHECK-NOT: unreachable
// CHECK: } // end sil function '$s4test23callTemporaryAllocationyyyyKXEKF'
func callTemporaryAllocation(_ perform: () throws -> Void) rethrows {
  try withUnsafeTemporaryAllocation(byteCount: 8, alignment: 8) { _ in
    sink(.pair(x: 1, y: 2))
    try perform()
  }
}
