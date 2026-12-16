// RUN: %target-swift-emit-silgen %s | %FileCheck %s --check-prefixes=CHECK,LOWERED
// RUN: %target-swift-emit-silgen -enable-sil-opaque-values %s | %FileCheck %s --check-prefixes=CHECK,OV

// The prototype preserves concurrency annotations instead of stripping
// them, so calls keep the callee's type and convert results with checked
// open/init_existential rather than unchecked casts.

@preconcurrency func returnsSendable() -> any Sendable { 42 }
@preconcurrency func returnsSendableObject() -> any Sendable & AnyObject { fatalError() }
@preconcurrency func returnsSendableFunction() -> @Sendable () -> () { {} }

func takesAny(_: Any) {}
func takesAnyObject(_: AnyObject) {}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result9returnAnyypyF :
// LOWERED:       apply {{%.*}} : {{.*}} -> @out any Sendable
// LOWERED:       open_existential_addr
// LOWERED:       init_existential_addr
// OV:            [[RESULT:%.*]] = apply {{%.*}}()
// OV:            open_existential_value {{%.*}}
// OV:            [[CAST:%.*]] = init_existential_value {{.*}}, $Any
// OV:            return [[CAST]]
func returnAny() -> Any {
  returnsSendable()
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result15returnAnyObjectyXlyF :
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}()
// CHECK:         open_existential_ref [[RESULT]]
// CHECK:         [[CAST:%.*]] = init_existential_ref {{.*}}, $AnyObject
// CHECK:         return [[CAST]]
func returnAnyObject() -> AnyObject {
  returnsSendableObject()
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result14returnFunctionyycyF :
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}()
// CHECK:         [[CAST:%.*]] = convert_function [[RESULT]] to $@callee_guaranteed () -> ()
// CHECK:         return [[CAST]]
func returnFunction() -> () -> () {
  returnsSendableFunction()
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result7passAnyyyF :
// LOWERED:       apply {{%.*}} : {{.*}} -> @out any Sendable
// LOWERED:       open_existential_addr
// LOWERED:       [[ARG:%.*]] = alloc_stack $Any
// LOWERED:       init_existential_addr [[ARG]],
// OV:            [[RESULT:%.*]] = apply {{%.*}}()
// OV:            open_existential_value {{%.*}}
// OV:            [[ARG:%.*]] = init_existential_value {{.*}}, $Any
// CHECK:         [[TAKES:%.*]] = function_ref @$s28preconcurrency_direct_result8takesAnyyyypF :
// CHECK:         apply [[TAKES]]([[ARG]])
func passAny() {
  takesAny(returnsSendable())
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result13passAnyObjectyyF :
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}()
// CHECK:         open_existential_ref [[RESULT]]
// CHECK:         [[ARG:%.*]] = init_existential_ref {{.*}}, $AnyObject
// CHECK:         [[TAKES:%.*]] = function_ref @$s28preconcurrency_direct_result14takesAnyObjectyyyXlF :
// CHECK:         apply [[TAKES]]([[ARG]])
func passAnyObject() {
  takesAnyObject(returnsSendableObject())
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result8storeAnyyyF :
// CHECK:         [[BOX:%.*]] = project_box
// LOWERED:       apply {{%.*}} : {{.*}} -> @out any Sendable
// LOWERED:       open_existential_addr
// LOWERED:       init_existential_addr [[BOX]],
// LOWERED:       apply {{%.*}} : {{.*}} -> @out any Sendable
// LOWERED:       open_existential_addr
// LOWERED:       [[TEMP:%.*]] = alloc_stack $Any
// LOWERED:       init_existential_addr [[TEMP]],
// LOWERED:       [[ACCESS:%.*]] = begin_access [modify] [unknown] [[BOX]]
// LOWERED:       copy_addr {{.*}} to [[ACCESS]]
// OV:            [[RESULT:%.*]] = apply {{%.*}}()
// OV:            open_existential_value {{%.*}}
// OV:            [[VALUE:%.*]] = init_existential_value {{.*}}, $Any
// OV:            store [[VALUE]] to [init] [[BOX]]
// OV:            [[RESULT2:%.*]] = apply {{%.*}}()
// OV:            open_existential_value {{%.*}}
// OV:            [[NEW:%.*]] = init_existential_value {{.*}}, $Any
// OV:            [[ACCESS:%.*]] = begin_access [modify] [unknown] [[BOX]]
// OV:            assign [[NEW]] to [[ACCESS]]
func storeAny() {
  var x: Any = returnsSendable()
  x = returnsSendable()
  takesAny(x)
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result14storeAnyObjectyyF :
// CHECK:         [[BOX:%.*]] = project_box
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}()
// CHECK:         open_existential_ref [[RESULT]]
// CHECK:         [[VALUE:%.*]] = init_existential_ref {{.*}}, $AnyObject
// CHECK:         store [[VALUE]] to [init] [[BOX]]
// CHECK:         [[RESULT2:%.*]] = apply {{%.*}}()
// CHECK:         open_existential_ref [[RESULT2]]
// CHECK:         [[NEW:%.*]] = init_existential_ref {{.*}}, $AnyObject
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[BOX]]
// CHECK:         assign [[NEW]] to [[ACCESS]]
func storeAnyObject() {
  var x: AnyObject = returnsSendableObject()
  x = returnsSendableObject()
  takesAnyObject(x)
}
