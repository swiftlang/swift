// RUN: %target-swift-frontend -o /dev/null -enable-sil-opaque-values -Xllvm -sil-print-types -emit-silgen-ossa %s -module-name test -swift-version 5 -target %target-swift-5.1-abi-triple -parse-stdlib -sil-verify-all
// RUN: %target-swift-frontend -o /dev/null -enable-sil-opaque-values -Xllvm -sil-print-types -emit-sil %s -module-name test -swift-version 5 -target %target-swift-5.1-abi-triple -parse-stdlib -sil-verify-all
// RUN: %target-swift-frontend -Xllvm -sil-print-types -emit-silgen %s -module-name test -swift-version 5 -target %target-swift-5.1-abi-triple -parse-stdlib -sil-verify-all | %FileCheck %s
// REQUIRES: concurrency

import Swift
import _Concurrency

struct MyError: Error {}

// withSplitContinuation allocates the result and error buffers with an
// ordinary alloc_stack, and the continuation is a scope inside them. The
// function runs on the caller's isolation, and the continuation is destroyed on
// both the normal and the error path.
// CHECK-LABEL: sil hidden [ossa] @$s4test21withSplitContinuationyS2iYaKF
// CHECK: [[BUF:%.*]] = alloc_stack $Builtin.Int32
// CHECK: [[ERR:%.*]] = alloc_stack $MyError
// CHECK: [[CONT:%.*]] = builtin "createSplitContinuation"<Builtin.Int32, MyError>([[BUF]] : $*Builtin.Int32, [[ERR]] : $*MyError) : $Builtin.RawUnsafeContinuation
// CHECK: try_apply {{%.*}}({{%.*}}, [[CONT]]) : $@caller_isolated @noescape @async @callee_guaranteed (@sil_isolated @sil_implicit_leading_param @guaranteed Builtin.ImplicitActor, Builtin.RawUnsafeContinuation) -> (Int, @error any Error), normal [[NORMAL:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK: [[NORMAL]]({{%.*}} : $Int):
// CHECK:   builtin "destroySplitContinuation"([[CONT]] : $Builtin.RawUnsafeContinuation) : $()
// CHECK:   dealloc_stack [[ERR]]
// CHECK:   dealloc_stack [[BUF]]
// CHECK:   return
// CHECK: [[ERROR]]({{%.*}} : @owned $any Error):
// CHECK:   builtin "destroySplitContinuation"([[CONT]] : $Builtin.RawUnsafeContinuation) : $()
// CHECK:   dealloc_stack [[ERR]]
// CHECK:   dealloc_stack [[BUF]]
// CHECK:   throw
func withSplitContinuation(_ value: Int) async throws -> Int {
  return try await Builtin.withSplitContinuation(
    Builtin.Int32.self, MyError.self
  ) {
    (continuation) async throws -> Int in
    _ = continuation
    return value
  }
}

// The handlers are optional non-escaping closures, and a handler the await
// doesn't have is nil. The error is delivered into a buffer, so the error
// successor takes no argument, and is thrown with its own type.
// CHECK-LABEL: sil hidden [ossa] @$s4test13awaitThrowing{{.*}} : $@convention(thin) @async
// CHECK-DAG: [[SLOT:%.*]] = alloc_stack $Builtin.Int32
// CHECK-DAG: [[ERR:%.*]] = alloc_stack $MyError
// CHECK-DAG: [[CANCEL:%.*]] = enum $Optional<@noescape @callee_guaranteed (UInt8) -> ()>, #Optional.some!enumelt
// CHECK-DAG: [[ESCALATE:%.*]] = enum $Optional<@noescape @callee_guaranteed (UInt8, UInt8) -> ()>, #Optional.none!enumelt
// CHECK: [[CONT:%.*]] = builtin "getSplitContinuationAddr"<Builtin.Int32, MyError>({{%.*}} : $Builtin.RawUnsafeContinuation, [[SLOT]] : $*Builtin.Int32, [[ERR]] : $*MyError, [[CANCEL]] : $Optional<@noescape @callee_guaranteed (UInt8) -> ()>, [[ESCALATE]] : $Optional<@noescape @callee_guaranteed (UInt8, UInt8) -> ()>)
// CHECK: await_async_continuation [[CONT]] : $Builtin.RawUnsafeContinuation, resume [[RESUME:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK: [[ERROR]]:
// CHECK:   load [trivial] [[ERR]] : $*MyError
// CHECK:   function_ref @swift_willThrowTyped
// CHECK:   throw {{%.*}} : $MyError
func awaitThrowing(
  _ continuation: Builtin.RawUnsafeContinuation,
  onCancel: (UInt8) -> Void
) async throws(MyError) -> Builtin.Int32 {
  return try await Builtin.awaitSplitThrowingContinuation(
    continuation, MyError.self, onCancel, nil)
}

// A continuation that can't throw has no error successor.
// CHECK-LABEL: sil hidden [ossa] @$s4test10awaitNever{{.*}} : $@convention(thin) @async
// CHECK: [[CONT:%.*]] = builtin "getSplitContinuationAddr"<Builtin.Int32, Never>(
// CHECK: await_async_continuation [[CONT]] : $Builtin.RawUnsafeContinuation, resume [[RESUME:bb[0-9]+]] // id:
func awaitNever(_ continuation: Builtin.RawUnsafeContinuation) async
    -> Builtin.Int32 {
  return await Builtin.awaitSplitThrowingContinuation(
    continuation, Never.self, nil, nil)
}

// A value that is returned indirectly is delivered straight into the indirect
// result, with no temporary to move it out of.
// CHECK-LABEL: sil hidden [ossa] @$s4test12awaitGeneric{{.*}} : $@convention(thin) @async <T, E where E : Error> (Builtin.RawUnsafeContinuation, @thick E.Type) -> (@out T, @error_indirect E)
// CHECK: bb0([[RESULT:%.*]] : $*T, [[ERRORRESULT:%.*]] : $*E, {{%.*}} : $Builtin.RawUnsafeContinuation, {{%.*}} : $@thick E.Type):
// CHECK: [[ERR:%.*]] = alloc_stack $E
// CHECK: [[CONT:%.*]] = builtin "getSplitContinuationAddr"<T, E>({{%.*}} : $Builtin.RawUnsafeContinuation, [[RESULT]] : $*T, [[ERR]] : $*E,
// CHECK: await_async_continuation [[CONT]] : $Builtin.RawUnsafeContinuation, resume [[RESUME:bb[0-9]+]], error [[ERROR:bb[0-9]+]]
// CHECK: [[RESUME]]:
// CHECK-NOT: copy_addr
// CHECK:   return
// CHECK: [[ERROR]]:
// CHECK:   copy_addr [take] [[ERR]] to [init]
// CHECK:   throw_addr
func awaitGeneric<T, E: Error>(
  _ continuation: Builtin.RawUnsafeContinuation, _ errorType: E.Type
) async throws(E) -> T {
  return try await Builtin.awaitSplitThrowingContinuation(
    continuation, E.self, nil, nil)
}
