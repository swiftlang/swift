// RUN: %target-swift-frontend -cxx-interoperability-mode=default -I %S/Inputs %s -emit-ir -Onone -module-name main | %FileCheck %s
//
// REQUIRES: OS=windows-msvc
// REQUIRES: CPU=x86_64
//
// The MSVC ABI passes small C++ classes with a trivial copy constructor and a
// non-trivial destructor in registers. They are address-only in Swift, so the
// argument is loaded from its address at the call.
// https://github.com/swiftlang/swift/issues/67288

import CustomDestructorsTrivialAbi

// CHECK-LABEL: define {{.*}}void @"$s4main9passToCxxyyF"()
// CHECK:         [[VALUE:%.*]] = load i32, ptr %{{.*}}
// CHECK:         {{call|invoke}} void @{{.*}}takeTrivialAbiParamByValue{{.*}}(i32 [[VALUE]])
public func passToCxx() {
  takeTrivialAbiParamByValue(TrivialAbiUserDtor(1))
}
