// RUN: %target-swift-frontend -emit-irgen %s -module-name m \
// RUN:     -enable-library-evolution \
// RUN:     -enable-callee-allocated-coro-abi \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN: | %FileCheck %s

// REQUIRES: swift_feature_CoroutineAccessors

// The dispatch thunk for a resilient class's `yielding mutate` is itself a
// coroutine.  When it is resumed, it passes on whether it is unwinding to the
// implementation it dispatched to.

open class C {
  public init() {}
  open var x: Int {
    get { 0 }
    yielding mutate { var v = 0; yield &v }
  }
}

// CHECK-LABEL: define{{.*}} @"$s1m1CC1xSivxTj"(
// CHECK:         [[RAMP:%.*]] = call swiftcc { ptr, ptr } %{{.*}}(ptr noalias [[FRAME:%.*]], ptr swiftcoro [[ALLOCATOR:%.*]], ptr swiftself %{{.*}})
// CHECK:         [[CONTINUATION:%.*]] = extractvalue { ptr, ptr } [[RAMP]], 0
// CHECK:         [[RESUMED:%.*]] = call { ptr, i1 } (...) @llvm.coro.suspend.retcon.sl_p0i1s(
// CHECK:         [[IS_UNWIND:%.*]] = extractvalue { ptr, i1 } [[RESUMED]], 1
// CHECK:         call swiftcc void [[CONTINUATION]](ptr noalias [[FRAME]], ptr swiftcoro [[ALLOCATOR]], i1 [[IS_UNWIND]])
// CHECK:       }
