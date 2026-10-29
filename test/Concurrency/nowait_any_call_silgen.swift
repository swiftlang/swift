// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -Xllvm -sil-print-types -emit-silgen -target %target-swift-6.2-abi-triple -disable-availability-checking -enable-experimental-feature OnewayCalls %s -module-name main -o %t/nowait_any_call_silgen.sil
// RUN: %FileCheck %s < %t/nowait_any_call_silgen.sil

// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// 'nowait' of a call of an actor isolated function runs the call on the
// callee's actor without waiting for it

actor Worker {
  func work() {}
  func workAsync() async {}
}

@MainActor func mainActorFunction() {}
func isolatedParameter(_ w: isolated Worker) {}

// A synchronous method which is isolated to the actor is enqueued on the
// actor, in a task whose operation is synchronous
// CHECK-LABEL: sil hidden [ossa] @$s4main10nowaitWorkyyAA6WorkerCF :
// CHECK-NOT: builtin "createAsyncTask"
// CHECK: function_ref @$ss14_enqueueOneway2on_yx_yxYictScARzlF
// CHECK-NOT: builtin "createAsyncTask"
// CHECK: } // end sil function '$s4main10nowaitWorkyyAA6WorkerCF'
func nowaitWork(_ w: Worker) {
  nowait w.work()
}

// CHECK-LABEL: sil hidden [ossa] @$s4main15nowaitWorkAsyncyyAA6WorkerCF :
// CHECK: [[EXEC:%.*]] = builtin "buildDefaultActorExecutorRef"<Worker>
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main15nowaitWorkAsyncyyAA6WorkerCF'
func nowaitWorkAsync(_ w: Worker) {
  nowait w.workAsync()
}

// A synchronous global actor isolated function is enqueued on its global
// actor
// CHECK-LABEL: sil hidden [ossa] @$s4main15nowaitMainActoryyF :
// CHECK: function_ref @$ss25_enqueueOnewayIsolatedAnyyyyyYAcF
// CHECK-NOT: builtin "createAsyncTask"
// CHECK: } // end sil function '$s4main15nowaitMainActoryyF'
func nowaitMainActor() {
  nowait mainActorFunction()
}

// A function isolated to an actor through an 'isolated' parameter runs in a
// task
// CHECK-LABEL: sil hidden [ossa] @$s4main23nowaitIsolatedParameteryyAA6WorkerCF :
// CHECK: builtin "createAsyncTask"
// CHECK: } // end sil function '$s4main23nowaitIsolatedParameteryyAA6WorkerCF'
func nowaitIsolatedParameter(_ w: Worker) {
  nowait isolatedParameter(w)
}

