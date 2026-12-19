// RUN: %target-swift-emit-silgen %s -target %target-swift-5.9-abi-triple | %FileCheck %s

func makeConsumer<T>(_: T.Type) -> (T) -> Void {
  { _ in }
}

// The reabstraction thunk must translate the function pattern of the
// expansion when it packs the arguments into a single tuple.
// CHECK-LABEL: sil hidden {{.*}}8consumer
// CHECK:         function_ref @[[THUNK:[^ ]+]] : {{.*}}(@pack_guaranteed Pack{repeat @callee_guaranteed
// CHECK:       sil shared {{.*}}[reabstraction_thunk] {{.*}}@[[THUNK]] :
// CHECK:         pack_element_get [[INDEX:%.*]] of
// CHECK:         tuple_pack_element_addr [[INDEX]] of
// CHECK:       } // end sil function '[[THUNK]]'
func consumer<each T>(_: repeat (each T).Type) -> ((repeat (each T) -> Int)) -> Void {
  makeConsumer((repeat (each T) -> Int).self)
}
