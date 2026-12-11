// RUN: %target-typecheck-verify-swift -target %target-swift-5.1-abi-triple -parse-as-library -emit-silgen %s
// RUN: %target-swift-frontend -target %target-swift-5.1-abi-triple -parse-as-library -emit-silgen -DSILGEN %s | %FileCheck %s

// REQUIRES: concurrency
// REQUIRES: OS=macosx


@MainActor
class C {
  // CHECK-LABEL: sil hidden [ossa] @$s27deinit_isolation_backdeploy1CCfD : $@convention(method) (@owned C) -> ()
  // CHECK: function_ref @swift_task_deinitOnExecutorMainActorBackDeploy :
  isolated deinit { }
}

// Make sure this function is available
// CHECK: sil hidden_external [serialized] [export_implementation] [available 12.0.0] @swift_task_deinitOnExecutorMainActorBackDeploy : $@convention(thin) (@owned AnyObject, @convention(thin) (@owned AnyObject) -> (), Builtin.Executor, Builtin.Word) -> ()

@available(SwiftStdlib 6.2, *)
@MainActor
class D {
  // CHECK-LABEL: sil hidden [available 26.0] [ossa] @$s27deinit_isolation_backdeploy1DCfD : $@convention(method) (@owned D) -> ()
  // CHECK: function_ref @swift_task_deinitOnExecutorMainActorBackDeploy :
  isolated deinit { }
}

@available(SwiftStdlib 6.3, *)
@MainActor
class E {
  // CHECK-LABEL: sil hidden [available 26.4] [ossa] @$s27deinit_isolation_backdeploy1ECfD : $@convention(method) (@owned E) -> ()
  // CHECK: function_ref @swift_task_deinitOnExecutor :
  isolated deinit { }
}

#if !SILGEN
@available(SwiftStdlib 6.2, *)
actor F {
  isolated deinit {} // expected-error{{isolated deinit is only available in macOS 26.4.0 or newer}}
}
#endif

@available(SwiftStdlib 6.3, *)
actor G {
  // CHECK-LABEL: sil hidden [available 26.4] [ossa] @$s27deinit_isolation_backdeploy1GCfD : $@convention(method) (@owned G) -> ()
  // CHECK: function_ref @swift_task_deinitOnExecutor :
  isolated deinit {}
}
