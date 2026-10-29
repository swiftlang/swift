// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -emit-sil -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls -D NO_ERRORS %s -module-name main -o %t/nowait_noescape_closure_argument.sil
// RUN: %FileCheck %s < %t/nowait_noescape_closure_argument.sil
// RUN: %target-swift-frontend -emit-sil -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls %s -module-name main -verify -o /dev/null

// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// A non-escaping closure argument of a 'nowait' call cannot be evaluated at the
// call site, because the escaping closure that runs the call later cannot
// capture it. It is formed in that closure instead, for a synchronous callee
// that is enqueued just like for a callee that runs in a task

actor Worker {
  func run(_ body: () -> Void) { body() }
  func run(_ value: Int, _ body: (Int) -> Void) { body(value) }
  func runAsync(_ body: () -> Void) async { body() }
}

@MainActor
func runOnMain(_ body: () -> Void) { body() }


#if NO_ERRORS

// CHECK-LABEL: sil hidden @$s4main20nowaitClosureToActoryyAA6WorkerCF :
// CHECK-NOT: builtin "createAsyncTask"
// CHECK: function_ref @$ss14_enqueueOneway2on_yx_yxYictScARzlF
// CHECK: } // end sil function '$s4main20nowaitClosureToActoryyAA6WorkerCF'
func nowaitClosureToActor(_ w: Worker) {
  nowait w.run { print("ran") }
}

// The value argument is still evaluated at the call site
// CHECK-LABEL: sil hidden @$s4main28nowaitValueAndClosureToActoryyAA6WorkerC_SitF :
// CHECK: function_ref @$ss14_enqueueOneway2on_yx_yxYictScARzlF
// CHECK: } // end sil function '$s4main28nowaitValueAndClosureToActoryyAA6WorkerC_SitF'
func nowaitValueAndClosureToActor(_ w: Worker, _ x: Int) {
  nowait w.run(x) { print($0) }
}

// CHECK-LABEL: sil hidden @$s4main24nowaitClosureToMainActoryyF :
// CHECK-NOT: builtin "createAsyncTask"
// CHECK: } // end sil function '$s4main24nowaitClosureToMainActoryyF'
func nowaitClosureToMainActor() {
  nowait runOnMain { print("ran") }
}

// An async callee runs in a task
// CHECK-LABEL: sil hidden @$s4main22nowaitClosureToAsyncFnyyAA6WorkerCF :
// CHECK: builtin "createAsyncTask
// CHECK: } // end sil function '$s4main22nowaitClosureToAsyncFnyyAA6WorkerCF'
func nowaitClosureToAsyncFn(_ w: Worker) {
  nowait w.runAsync { print("ran") }
}

#else

// A non-escaping parameter cannot be forwarded to a call that runs later
func forwardNonescapingParameter(_ w: Worker, _ body: () -> Void) {
  // expected-note@-1{{parameter 'body' is implicitly non-escaping}}
  nowait w.run(body) // expected-error{{escaping closure captures non-escaping parameter 'body'}} expected-note{{captured here}}
}

// A closure argument cannot capture a non-escapable value, as the call runs
// after the caller moved on, like the operation of a task
func captureNonEscapable(_ w: Worker, _ numbers: [Int]) {
  // expected-note@-1:41{{it depends on the lifetime of argument 'numbers'}}
  let s = numbers.span // expected-error@:7{{lifetime-dependent variable 's' escapes its scope}}
  nowait w.run { print(s.count) } // expected-note@:10{{this use causes the lifetime-dependent value to escape}}
}

func captureNonEscapableAsync(_ w: Worker, _ numbers: [Int]) {
  // expected-note@-1:46{{it depends on the lifetime of argument 'numbers'}}
  let s = numbers.span // expected-error@:7{{lifetime-dependent variable 's' escapes its scope}}
  nowait w.runAsync { print(s.count) } // expected-note@:3{{this use causes the lifetime-dependent value to escape}}
}

// An awaited call can, the caller waits for it
func awaitNonEscapable(_ w: Worker, _ numbers: [Int]) async {
  let s = numbers.span
  await w.run { print(s.count) }
}

#endif
