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
