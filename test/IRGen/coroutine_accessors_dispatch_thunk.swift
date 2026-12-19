// RUN: %target-swift-frontend -emit-irgen %s -module-name m -parse-stdlib \
// RUN:     -enable-library-evolution \
// RUN:     -enable-callee-allocated-coro-abi \
// RUN:     -enable-experimental-feature CoroutineAccessors \
// RUN: | %FileCheck %s --check-prefixes=CHECK,CHECK-SWIFTCC

// On arm64e, the thunk calls the continuation through a signed pointer.
// RUN: %if CODEGENERATOR=AArch64 %{ %swift -target arm64e-apple-macos15.0 -emit-irgen %s -module-name m -parse-stdlib -enable-library-evolution -enable-callee-allocated-coro-abi -enable-experimental-feature CoroutineAccessors | %FileCheck %s --check-prefixes=CHECK,CHECK-SWIFTCC,PTRAUTH %}

// With the swiftcorocc convention.
// RUN: %if CODEGENERATOR=AArch64 %{ %swift -target arm64-apple-macos15.0 -emit-irgen %s -module-name m -parse-stdlib -enable-library-evolution -enable-callee-allocated-coro-abi -enable-experimental-feature CoroutineAccessors -enable-arm64-corocc | %FileCheck %s --check-prefixes=CHECK,CHECK-COROCC %}

// REQUIRES: swift_feature_CoroutineAccessors

// The dispatch thunk for a resilient class's `yielding mutate` is itself a
// coroutine.  When it is resumed, it passes on whether it is unwinding to the
// implementation it dispatched to.

open class C {
  public init() {}
  open var x: Builtin.Int64 {
    get { Builtin.zeroInitializer() }
    yielding mutate {
      var v: Builtin.Int64 = Builtin.zeroInitializer()
      yield &v
    }
  }
}

// CHECK-LABEL: define{{.*}} @"$s1m1CC1xBi64_vxTj"(
// CHECK-SWIFTCC: [[RAMP:%.*]] = call swiftcc { ptr, ptr } %{{.*}}(ptr noalias [[FRAME:%.*]], ptr swiftcoro [[ALLOCATOR:%.*]], ptr swiftself %{{.*}})
// CHECK-COROCC:  [[RAMP:%.*]] = call swiftcorocc { ptr, ptr } %{{.*}}(ptr noalias [[FRAME:%.*]], ptr swiftcoro [[ALLOCATOR:%.*]], ptr swiftself %{{.*}})
// CHECK:         [[CONTINUATION:%.*]] = extractvalue { ptr, ptr } [[RAMP]], 0
// CHECK:         [[RESUMED:%.*]] = call { ptr, i1 } (...) @llvm.coro.suspend.retcon.sl_p0i1s(
// CHECK:         [[IS_UNWIND:%.*]] = extractvalue { ptr, i1 } [[RESUMED]], 1
// CHECK-SWIFTCC: call swiftcc void [[CONTINUATION]](ptr noalias [[FRAME]], ptr swiftcoro [[ALLOCATOR]], i1 [[IS_UNWIND]])
// CHECK-COROCC:  call swiftcorocc void [[CONTINUATION]](ptr noalias [[FRAME]], ptr swiftcoro [[ALLOCATOR]], i1 [[IS_UNWIND]])
// PTRAUTH-SAME:  [ "ptrauth"(i32 0, i64 %{{.*}}) ]
// CHECK:       }
