// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-library-evolution -target %target-swift-5.9-abi-triple %s | %FileCheck %s

// Access to a stored pack expansion tuple, with elements whose lowering
// depends on the type expansion context: a resilient type under library
// evolution, and an opaque type.

public struct Resilient {}

public protocol P {}
struct S: P {}
func makeOpaque() -> some P { S() }

struct Tuple<each V> {
  var values: (repeat each V)
}

func wrap<T>(_ x: T) -> Tuple<Int, T> { Tuple(values: (1, x)) }

// CHECK-LABEL: sil hidden [ossa] @$s4main13readResilientySi_AA0C0VtAA5TupleVySi_ADQPGF :
// CHECK:         struct_extract {{%.*}} : $Tuple<Int, Resilient>, #Tuple.values
// CHECK-LABEL: } // end sil function '$s4main13readResilientySi_AA0C0VtAA5TupleVySi_ADQPGF'
func readResilient(_ t: Tuple<Int, Resilient>) -> (Int, Resilient) {
  t.values
}

// CHECK-LABEL: sil hidden [ossa] @$s4main15modifyResilientyyAA5TupleVySi_AA0C0VQPGzF :
// CHECK:         struct_element_addr {{%.*}} : $*Tuple<Int, Resilient>, #Tuple.values
// CHECK-LABEL: } // end sil function '$s4main15modifyResilientyyAA5TupleVySi_AA0C0VQPGzF'
func modifyResilient(_ t: inout Tuple<Int, Resilient>) {
  t.values = (2, Resilient())
}

// CHECK-LABEL: sil hidden [ossa] @$s4main10readOpaqueSiyF :
// CHECK:         struct_extract {{%.*}} : $Tuple<Int, S>, #Tuple.values
// CHECK-LABEL: } // end sil function '$s4main10readOpaqueSiyF'
func readOpaque() -> Int {
  let t = wrap(makeOpaque())
  return t.values.0
}

// CHECK-LABEL: sil hidden [ossa] @$s4main12modifyOpaqueyyF :
// CHECK:         struct_element_addr {{%.*}} : $*Tuple<Int, S>, #Tuple.values
// CHECK-LABEL: } // end sil function '$s4main12modifyOpaqueyyF'
func modifyOpaque() {
  var t = wrap(makeOpaque())
  t.values.0 = 2
}
