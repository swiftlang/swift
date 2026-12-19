// RUN: %target-swift-emit-ir -O -primary-file %s 2>&1 | %FileCheck %s

// REQUIRES: OS=macosx || OS=linux-gnu

// CHECK-LABEL: define swiftcc {{.*}} ptr @"$s31pointer_alloc_dealloc_alignment3fooSpySiGyF"
// CHECK:         {{%.*}} = tail call {{.*}} ptr @swift_slowAlloc({{i64|i32}} 1, {{i64|i64}} 3)
public func foo() -> UnsafeMutablePointer<UInt32> {
  .allocate(capacity: 1)
}

// CHECK-LABEL: define swiftcc {{.*}} ptr @"$s31pointer_alloc_dealloc_alignment3barSrySiGyF"
// CHECK:         {{%.*}} = tail call {{.*}} ptr @swift_slowAlloc({{i64|i32}} 40, {{i64|i64}} 3)
public func bar() -> UnsafeMutableBufferPointer<UInt32> {
  .allocate(capacity: 10)
}
