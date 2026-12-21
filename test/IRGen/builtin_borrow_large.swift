// RUN: %target-swift-frontend -sil-verify-all -enable-experimental-feature Lifetimes -O -disable-llvm-optzns -emit-ir -module-name main %s | %FileCheck %s
// RUN: %target-swift-frontend -sil-verify-all -enable-experimental-feature Lifetimes -disable-llvm-optzns -emit-ir -verify -module-name main %s

// REQUIRES: swift_feature_Lifetimes
// REQUIRES: optimized_stdlib

public struct BigPod { var a, b, c, d, e: Int }
public struct BigArc { var a, b, c, d, e: AnyObject }
public struct Container { var field: BigPod }

@_silgen_name("makeBigPod")
func makeBigPod() -> BigPod

@_silgen_name("makeBigArc")
func makeBigArc() -> BigArc


// CHECK-LABEL: define {{.*}} @"$s{{.*}}12borrowBigPod
// CHECK:         ret ptr %0
@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
@_lifetime(borrow target)
public func borrowBigPod(_ target: BigPod) -> Ref<BigPod> {
	return Ref(target)
}

// TODO: Eliminate the remaining unused copy onto the stack.
//
// CHECK-LABEL: define {{.*}} @"$s{{.*}}12borrowBigArc
// CHECK:         [[BUF:%[0-9]+]] = alloca
// CHECK-NEXT:    @llvm.lifetime.start
// CHECK-NEXT:    memcpy{{.*}} [[BUF]], {{.*}} %0
// CHECK-NEXT:    @llvm.lifetime.end
// CHECK-NEXT:    ret ptr %0
@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
@_lifetime(borrow target)
public func borrowBigArc(_ target: BigArc) -> Ref<BigArc> {
	return Ref(target)
}

@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
@_silgen_name("takeBorrowBigPod")
func takeBorrowBigPod(_: Ref<BigPod>)

// CHECK-LABEL: define {{.*}} @"$s{{.*}}17borrowBigPodLocal
// CHECK:         call {{.*}} @makeBigPod(ptr noalias sret(%T4main6BigPodV) captures(none) [[LOCAL_POD:%.*]])
// CHECK:         call {{.*}} @takeBorrowBigPod(ptr [[LOCAL_POD]])
@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
public func borrowBigPodLocal() {
	let target = makeBigPod()
	takeBorrowBigPod(Ref(target))
}

// CHECK-LABEL: define {{.*}} @"$s{{.*}}11derefBigPod
@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
public func derefBigPod(_ borrow: Ref<BigPod>) -> BigPod {
	// CHECK:     store ptr %1, ptr [[TMP:%.*]], align
	// CHECK:     [[BORROW:%.*]] = load ptr, ptr [[TMP]]
	// copying the value from the borrow target to the return buffer:
    // CHECK:     [[BORROW_A:%.*]] = getelementptr inbounds nuw %T4main6BigPodV, ptr [[BORROW]], i32 0, i32 0
    // CHECK:     [[BORROW_A_VALUE:%.*]] = getelementptr inbounds nuw %TSi, ptr [[BORROW_A]], i32 0, i32 0
    // CHECK:     [[A_VALUE:%.*]] = load [[WORD:i[0-9]+]], ptr [[BORROW_A_VALUE]], align
    // CHECK:     [[RESULT_A:%.*]] = getelementptr inbounds nuw %T4main6BigPodV, ptr %0, i32 0, i32 0
    // CHECK:     [[RESULT_A_VALUE:%.*]] = getelementptr inbounds nuw %TSi, ptr [[RESULT_A]], i32 0, i32 0
    // CHECK:     store [[WORD]] [[A_VALUE]], ptr [[RESULT_A_VALUE]], align
	return borrow.value
}

@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
public func derefBigArc(_ borrow: Ref<BigArc>) -> BigArc {
	return borrow.value
}

// Passing the same field by value and by Ref used to make LoadableByAddress
// rewrite the borrow twice.
@available(macOS 26, iOS 26, watchOS 26, tvOS 26, visionOS 26, *)
public func passField(_ input: Container, to use: (BigPod, Ref<BigPod>) -> Void) {
	let field = input.field
	use(field, Ref(field))
}
