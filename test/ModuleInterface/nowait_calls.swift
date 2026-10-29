// RUN: %empty-directory(%t)
// RUN: %target-swift-emit-module-interface(%t/Library.swiftinterface) %s -module-name Library -target %target-swift-6.2-abi-triple -enable-experimental-feature OnewayCalls
// RUN: %target-swift-typecheck-module-from-interface(%t/Library.swiftinterface) -module-name Library
// RUN: %FileCheck %s < %t/Library.swiftinterface

// REQUIRES: concurrency
// REQUIRES: swift_feature_OnewayCalls

// An inlinable body which uses 'nowait' is printed into the module interface,
// so its declaration is guarded by '$OnewayCalls' for compilers which cannot
// parse 'nowait'. Bodies which are not printed need no guard

public actor Worker {
  public func tick() {}
}

// CHECK: #if compiler(>=5.3) && $OnewayCalls
// CHECK-NEXT: @inlinable public func inlinableNowait(_ worker: Library::Worker) {
// CHECK-NEXT: nowait worker.tick()
// CHECK-NEXT: }
// CHECK-NEXT: #endif
@inlinable public func inlinableNowait(_ worker: Worker) {
  nowait worker.tick()
}

// CHECK: #if compiler(>=5.3) && $OnewayCalls
// CHECK-NEXT: public var inlinableNowaitInAccessor: Swift::Int {
// CHECK: nowait worker.tick()
// CHECK: #endif
public let worker = Worker()
public var inlinableNowaitInAccessor: Int {
  @inlinable get {
    nowait worker.tick()
    return 0
  }
}

// CHECK-NOT: $OnewayCalls
// CHECK: public func nonInlinableNowait(_ worker: Library::Worker){{$}}
public func nonInlinableNowait(_ worker: Worker) {
  nowait worker.tick()
}
