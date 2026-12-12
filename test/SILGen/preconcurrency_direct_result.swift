// RUN: %target-swift-emit-silgen %s | %FileCheck %s --check-prefixes=CHECK,LOWERED
// RUN: %target-swift-emit-silgen -enable-sil-opaque-values %s | %FileCheck %s --check-prefixes=CHECK,OV

@preconcurrency func returnsSendable() -> any Sendable { 42 }
@preconcurrency func returnsSendableObject() -> any Sendable & AnyObject { fatalError() }
@preconcurrency func returnsSendableFunction() -> @Sendable () -> () { {} }

func takesAny(_: Any) {}
func takesAnyObject(_: AnyObject) {}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result9returnAnyypyF :
// LOWERED:       [[ADDR:%.*]] = unchecked_addr_cast %0 to $*any Sendable
// LOWERED:       apply {{%.*}}([[ADDR]])
// OV:            [[RESULT:%.*]] = apply {{%.*}}()
// OV:            [[CAST:%.*]] = unchecked_value_cast [[RESULT]] to $Any
// OV:            return [[CAST]]
func returnAny() -> Any {
  returnsSendable()
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result15returnAnyObjectyXlyF :
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}()
// CHECK:         [[CAST:%.*]] = unchecked_ref_cast [[RESULT]] to $AnyObject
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
// LOWERED:       [[TEMP:%.*]] = alloc_stack $any Sendable
// LOWERED:       apply {{%.*}}([[TEMP]])
// LOWERED:       [[ARG:%.*]] = unchecked_addr_cast [[TEMP]] to $*Any
// OV:            [[RESULT:%.*]] = apply {{%.*}}()
// OV:            [[ARG:%.*]] = unchecked_value_cast [[RESULT]] to $Any
// CHECK:         [[TAKES:%.*]] = function_ref @$s28preconcurrency_direct_result8takesAnyyyypF :
// CHECK:         apply [[TAKES]]([[ARG]])
func passAny() {
  takesAny(returnsSendable())
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result13passAnyObjectyyF :
// CHECK:         [[RESULT:%.*]] = apply {{%.*}}()
// CHECK:         [[ARG:%.*]] = unchecked_ref_cast [[RESULT]] to $AnyObject
// CHECK:         [[TAKES:%.*]] = function_ref @$s28preconcurrency_direct_result14takesAnyObjectyyyXlF :
// CHECK:         apply [[TAKES]]([[ARG]])
func passAnyObject() {
  takesAnyObject(returnsSendableObject())
}

// CHECK-LABEL: sil hidden [ossa] {{.*}}@$s28preconcurrency_direct_result8storeAnyyyF :
// CHECK:         [[BOX:%.*]] = project_box
// LOWERED:       [[INIT:%.*]] = unchecked_addr_cast [[BOX]] to $*any Sendable
// LOWERED:       apply {{%.*}}([[INIT]])
// OV:            [[RESULT:%.*]] = apply {{%.*}}()
// OV:            [[VALUE:%.*]] = unchecked_value_cast [[RESULT]] to $Any
// OV:            store [[VALUE]] to [init] [[BOX]]
// LOWERED:       [[TEMP:%.*]] = alloc_stack $any Sendable
// LOWERED:       apply {{%.*}}([[TEMP]])
// LOWERED:       [[NEW:%.*]] = unchecked_addr_cast [[TEMP]] to $*Any
// LOWERED:       [[ACCESS:%.*]] = begin_access [modify] [unknown] [[BOX]]
// LOWERED:       copy_addr [take] [[NEW]] to [[ACCESS]]
// OV:            [[RESULT2:%.*]] = apply {{%.*}}()
// OV:            [[NEW:%.*]] = unchecked_value_cast [[RESULT2]] to $Any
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
// CHECK:         [[VALUE:%.*]] = unchecked_ref_cast [[RESULT]] to $AnyObject
// CHECK:         store [[VALUE]] to [init] [[BOX]]
// CHECK:         [[RESULT2:%.*]] = apply {{%.*}}()
// CHECK:         [[NEW:%.*]] = unchecked_ref_cast [[RESULT2]] to $AnyObject
// CHECK:         [[ACCESS:%.*]] = begin_access [modify] [unknown] [[BOX]]
// CHECK:         assign [[NEW]] to [[ACCESS]]
func storeAnyObject() {
  var x: AnyObject = returnsSendableObject()
  x = returnsSendableObject()
  takesAnyObject(x)
}
