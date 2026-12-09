// RUN: %target-swift-emit-ir -module-name test -enable-experimental-feature OnceFunctions %s | %FileCheck %s

// REQUIRES: swift_feature_OnceFunctions
// REQUIRES: PTRSIZE=64

public func identity<T>(_ f: @escaping (T) -> Void) -> (T) -> Void { f }

public func makeCalledAtMostOnce(_ f: @escaping (Int) -> Void) -> @callable(once) (Int) -> Void {
  return identity(f)
}

public func callAtMostOnceThroughThunk(_ f: @callable(once) (Int) -> ()) { f(1) }
public func dontCallAtMostOnceThroughThunk(_ f: @callable(once) (Int) -> ()) { /* never called */ }

final class Tracker {
  deinit { print("Tracker") }
}

// CHECK-LABEL: define{{.*}} swiftcc void @"$s4test33calledThroughThunkReleasesCaptureyyF"()
// CHECK: [[TRACKER:%.*]] = call swiftcc ptr @"$s4test7TrackerCACycfC"
// CHECK: call ptr @swift_retain(ptr returned [[TRACKER]])
// CHECK: [[CLOSURE:%.*]] = call swiftcc { ptr, ptr } @"$s4test20makeCalledAtMostOnceyySiXOoySicF"(ptr @"$s4test33calledThroughThunkReleasesCaptureyyFySicfU_TA{{.*}}", ptr [[TRACKER]])
// CHECK: [[CLOSURE_FN:%.*]] = extractvalue { ptr, ptr } [[CLOSURE]], 0
// CHECK: [[CLOSURE_CTX:%.*]] = extractvalue { ptr, ptr } [[CLOSURE]], 1
// CHECK: call void @swift_release(ptr [[TRACKER]])
// CHECK: call swiftcc void @"$s4test26callAtMostOnceThroughThunkyyySiXEOonF"(ptr [[CLOSURE_FN]], ptr [[CLOSURE_CTX]])
// CHECK: call void @swift_release(ptr [[TRACKER]])
// CHECK: ret void
public func calledThroughThunkReleasesCapture() {
  let t = Tracker()
  callAtMostOnceThroughThunk(makeCalledAtMostOnce { _ in _ = t })
}

// CHECK-LABEL: define{{.*}} swiftcc void @"$s4test38neverCalledThroughThunkReleasesCaptureyyF"()
// CHECK: [[TRACKER:%.*]] = call swiftcc ptr @"$s4test7TrackerCACycfC"
// CHECK: call ptr @swift_retain(ptr returned [[TRACKER]])
// CHECK: [[CLOSURE:%.*]] = call swiftcc { ptr, ptr } @"$s4test20makeCalledAtMostOnceyySiXOoySicF"(ptr @"$s4test38neverCalledThroughThunkReleasesCaptureyyFySicfU_TA{{.*}}", ptr [[TRACKER]])
// CHECK: [[CLOSURE_FN:%.*]] = extractvalue { ptr, ptr } [[CLOSURE]], 0
// CHECK: [[CLOSURE_CTX:%.*]] = extractvalue { ptr, ptr } [[CLOSURE]], 1
// CHECK: call void @swift_release(ptr [[TRACKER]])
// CHECK: call swiftcc void @"$s4test30dontCallAtMostOnceThroughThunkyyySiXEOonF"(ptr [[CLOSURE_FN]], ptr [[CLOSURE_CTX]])
// CHECK: call void @swift_release(ptr [[TRACKER]])
// CHECK: ret void
public func neverCalledThroughThunkReleasesCapture() {
  let t = Tracker()
  dontCallAtMostOnceThroughThunk(makeCalledAtMostOnce { _ in _ = t })
}
