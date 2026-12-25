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
func isolatedParameterAsync(_ w: isolated Worker) async {}

protocol Workable: Actor {
  func workAsync() async
}

// An actor with a custom executor: it runs on the executor of another actor
actor CustomExecutorWorker {
  let host = Worker()
  nonisolated var unownedExecutor: UnownedSerialExecutor {
    host.unownedExecutor
  }
  func workAsync() async {}
}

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
// task, which starts on the actor passed to the parameter
// CHECK-LABEL: sil hidden [ossa] @$s4main23nowaitIsolatedParameteryyAA6WorkerCF :
// CHECK: [[EXEC:%.*]] = builtin "buildDefaultActorExecutorRef"<Worker>
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main23nowaitIsolatedParameteryyAA6WorkerCF'
func nowaitIsolatedParameter(_ w: Worker) {
  nowait isolatedParameter(w)
}

// CHECK-LABEL: sil hidden [ossa] @$s4main28nowaitIsolatedParameterAsyncyyAA6WorkerCF :
// CHECK: [[EXEC:%.*]] = builtin "buildDefaultActorExecutorRef"<Worker>
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main28nowaitIsolatedParameterAsyncyyAA6WorkerCF'
func nowaitIsolatedParameterAsync(_ w: Worker) {
  nowait isolatedParameterAsync(w)
}

// An existential actor, and an actor with a custom executor, are asked for
// their executor
// CHECK-LABEL: sil hidden [ossa] @$s4main17nowaitExistentialyyAA8Workable_pF :
// CHECK: [[EXEC:%.*]] = extract_executor {{%.*}} : $any Workable
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main17nowaitExistentialyyAA8Workable_pF'
func nowaitExistential(_ w: any Workable) {
  nowait w.workAsync()
}

// CHECK-LABEL: sil hidden [ossa] @$s4main20nowaitCustomExecutoryyAA0cD6WorkerCF :
// CHECK: [[EXEC:%.*]] = extract_executor {{%.*}} : $CustomExecutorWorker
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main20nowaitCustomExecutoryyAA0cD6WorkerCF'
func nowaitCustomExecutor(_ w: CustomExecutorWorker) {
  nowait w.workAsync()
}

// The operation closure is not isolated, and does not hop off the callee's
// executor, which the task starts on, before it makes the call
// CHECK-LABEL: sil private [closure] [ossa] @$s4main20nowaitCustomExecutoryyAA0cD6WorkerCFyyYaKXOfU_ :
// CHECK-NOT: hop_to_executor
// CHECK: apply {{%.*}}({{%.*}}) : $@convention(method) @async (@sil_isolated @guaranteed CustomExecutorWorker) -> ()
// CHECK-NOT: hop_to_executor
// CHECK: } // end sil function '$s4main20nowaitCustomExecutoryyAA0cD6WorkerCFyyYaKXOfU_'

// A function value isolated to a global actor, or through an 'isolated'
// parameter
// CHECK-LABEL: sil hidden [ossa] @$s4main20nowaitMainActorValueyyyyScMYccF :
// CHECK: [[EXEC:%.*]] = builtin "buildMainActorExecutorRef"()
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main20nowaitMainActorValueyyyyScMYccF'
func nowaitMainActorValue(_ f: @escaping @MainActor () -> Void) {
  nowait f()
}

// CHECK-LABEL: sil hidden [ossa] @$s4main28nowaitIsolatedParameterValueyyyAA6WorkerCYic_ADtF :
// CHECK: [[EXEC:%.*]] = builtin "buildDefaultActorExecutorRef"<Worker>
// CHECK: [[SOME_EXEC:%.*]] = enum $Optional<Builtin.Executor>, #Optional.some!enumelt, [[EXEC]] : $Builtin.Executor
// CHECK: builtin "createAsyncTask"({{.*}} : $Int, [[SOME_EXEC]] : $Optional<Builtin.Executor>,
// CHECK: } // end sil function '$s4main28nowaitIsolatedParameterValueyyyAA6WorkerCYic_ADtF'
func nowaitIsolatedParameterValue(_ f: @escaping (isolated Worker) -> Void,
                                _ w: Worker) {
  nowait f(w)
}

