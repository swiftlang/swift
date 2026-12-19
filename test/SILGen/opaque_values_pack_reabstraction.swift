// RUN: %target-swift-emit-silgen -enable-sil-opaque-values -module-name main -target %target-swift-5.9-abi-triple %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main -target %target-swift-5.9-abi-triple %s -o /dev/null

// A reabstraction thunk that passes its argument as a pack element passes it
// by address.

func returnFunction<each Input, Output>(args: repeat (each Input).Type, result: Output.Type)
    -> (repeat each Input) -> Output { fatalError() }

func test() {
  _ = returnFunction(args: String.self, result: [String].self)
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] [opaque] @$sSS_QSiSaySSGIegpr_SSAAIeggo_TR :
// CHECK:       bb0([[ARG:%.*]] : @guaranteed $String,
// CHECK:         [[PACK:%.*]] = alloc_pack $Pack{String}
// CHECK:         [[TEMP:%.*]] = alloc_stack $String
// CHECK:         [[COPY:%.*]] = copy_value [[ARG]]
// CHECK:         store [[COPY]] to [init] [[TEMP]]
// CHECK:         [[INDEX:%.*]] = scalar_pack_index 0 of $Pack{String}
// CHECK:         pack_element_set [[TEMP]] into [[INDEX]] of [[PACK]]
// CHECK-LABEL: } // end sil function '$sSS_QSiSaySSGIegpr_SSAAIeggo_TR'

// A reabstraction thunk from a pack result to a direct opaque tuple result
// collects the pack in a stack slot and loads the tuple from it.

func callGeneric<T>(_ f: () -> T) -> T { f() }

func passPack<each T>(_ f: @escaping () -> (repeat each T)) -> (repeat each T) {
  callGeneric(f)
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] [opaque] @$sxxQp_QSiIgk_xxQp_tIegr_RvzlTR :
// CHECK-SAME:    $@convention(thin) <each T> (@guaranteed @noescape @callee_guaranteed () -> @pack_out Pack{repeat each T}) -> @out (repeat each T) {
// CHECK:       bb0([[FN:%.*]] : @guaranteed $@noescape @callee_guaranteed () -> @pack_out Pack{repeat each T}):
// CHECK:         [[SLOT:%.*]] = alloc_stack $(repeat each T)
// CHECK:         [[PACK:%.*]] = alloc_pack $Pack{repeat each T}
// CHECK:         [[ELT:%.*]] = tuple_pack_element_addr {{%.*}} of [[SLOT]]
// CHECK:         pack_element_set [[ELT]] into {{%.*}} of [[PACK]]
// CHECK:         apply [[FN]]([[PACK]])
// CHECK:         [[RESULT:%.*]] = load [take] [[SLOT]]
// CHECK:         dealloc_pack [[PACK]]
// CHECK:         dealloc_stack [[SLOT]]
// CHECK:         return [[RESULT]]
// CHECK-LABEL: } // end sil function '$sxxQp_QSiIgk_xxQp_tIegr_RvzlTR'

func callGenericThrows<T>(_ f: () throws -> T) rethrows -> T { try f() }

func passPackThrows<each T>(_ f: @escaping () throws -> (repeat each T)) throws -> (repeat each T) {
  try callGenericThrows(f)
}

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] [opaque] @$sxxQp_QSis5Error_pIgkzo_xxQp_tsAA_pIegrzo_RvzlTR :
// CHECK:         [[SLOT:%.*]] = alloc_stack $(repeat each T)
// CHECK:         [[PACK:%.*]] = alloc_pack $Pack{repeat each T}
// CHECK:         try_apply {{%.*}}([[PACK]]) {{.*}}, normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK:       [[NORMAL]]({{%.*}} : $()):
// CHECK:         [[RESULT:%.*]] = load [take] [[SLOT]]
// CHECK:         dealloc_pack [[PACK]]
// CHECK:         dealloc_stack [[SLOT]]
// CHECK:         return [[RESULT]]
// CHECK:       [[ERROR]]([[ERR:%.*]] : @owned $any Error):
// CHECK:         dealloc_pack [[PACK]]
// CHECK:         dealloc_stack [[SLOT]]
// CHECK:         throw [[ERR]]
// CHECK-LABEL: } // end sil function '$sxxQp_QSis5Error_pIgkzo_xxQp_tsAA_pIegrzo_RvzlTR'

// A reabstraction thunk from a direct opaque tuple result to a pack result
// stores the tuple before moving its elements into the pack.

struct Holder<U> { var f: () -> U }

func unwrapPack<each T>(_ h: Holder<(repeat each T)>) -> () -> (repeat each T) { h.f }

// CHECK-LABEL: sil shared [transparent] [serialized] [reabstraction_thunk] [ossa] [opaque] @$sxxQp_tIegr_xxQp_QSiIegk_RvzlTR :
// CHECK:       bb0({{%.*}} : $*Pack{repeat each T}, [[FN:%.*]] : @guaranteed $@callee_guaranteed () -> @out (repeat each T)):
// CHECK:         [[SLOT:%.*]] = alloc_stack $(repeat each T)
// CHECK:         [[RESULT:%.*]] = apply [[FN]]()
// CHECK-NEXT:    store [[RESULT]] to [init] [[SLOT]]
// CHECK:         [[ELT:%.*]] = tuple_pack_element_addr {{%.*}} of [[SLOT]]
// CHECK:         load [take] [[ELT]]
// CHECK-LABEL: } // end sil function '$sxxQp_tIegr_xxQp_QSiIegk_RvzlTR'
