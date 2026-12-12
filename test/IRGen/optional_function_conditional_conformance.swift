// RUN: %target-swift-frontend -module-name main -emit-ir %s | %FileCheck %s

// https://github.com/swiftlang/swift/issues/90786
// For a conformance of Optional whose Wrapped type is a function type, the
// witness thunk's self parameter has a non-formal lowered type, Optional of a
// SIL function type. IRGen used to take Self from it and crash searching it
// for fulfillments; it now takes the formal Self from the conformance.

protocol P {
  func f()
}

extension Optional: P where Wrapped == () -> () {
  func f() {}
}

// The witness thunk for P.f() in the conformance of (() -> ())? is emitted.
// CHECK: define {{.*}} @"$syycSg4main1PA2bCP1fyyFTW"(

protocol Q {
  func g()
}

extension Q {
  func g() {}
}

extension Optional: Q where Wrapped == () -> () {}

// The thunk for Q.g() forwards to the default implementation. The Self
// witness table it received is cached under the formal Self type, so it is
// reused rather than referenced again.
// CHECK-LABEL: define {{.*}} @"$syycSg4main1QA2bCP1gyyFTW"(
// CHECK-NEXT:  entry:
// CHECK-NEXT:    call swiftcc void @"$s4main1QPAAE1gyyF"(ptr %Self, ptr %SelfWitnessTable,
