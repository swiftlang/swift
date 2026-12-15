// RUN: %empty-directory(%t)
// RUN: %target-swift-frontend -cxx-interoperability-mode=default -I %S/Inputs %s -emit-ir -Onone -module-name main -o %t/out.ll
// RUN: %FileCheck %s --check-prefix=ARGUMENT < %t/out.ll
// RUN: %FileCheck %s --check-prefix=RESULT < %t/out.ll
// RUN: %FileCheck %s --check-prefix=CALLBACK < %t/out.ll
// RUN: %FileCheck %s --check-prefix=PRODUCER < %t/out.ll
//
// REQUIRES: PTRSIZE=64
// REQUIRES: CPU=x86_64 || CPU=arm64 || CPU=arm64e || CPU=aarch64
// The MSVC ABI returns these classes indirectly.
// UNSUPPORTED: OS=windows-msvc
//
// A C++ class with the trivial_abi attribute is address-only in Swift, but
// passed and returned in registers at C++ call boundaries.

import TrivialAbiAttribute

// An argument is loaded from its address and passed in a register. The call is
// an invoke if the C++ function can throw.
// ARGUMENT-LABEL: define {{.*}}void @"$s4main9passToCxxyyF"()
// ARGUMENT:         [[VALUE:%.*]] = load i64, ptr %{{.*}}
// ARGUMENT:         {{call|invoke}} void @{{.*}}takePairByValue{{.*}}(i64 [[VALUE]])
public func passToCxx() {
  takePairByValue(TrivialABIPair(1, 2))
}

// A result is returned in a register and stored to the indirect result.
// RESULT-LABEL: define {{.*}} @"$s4main13returnFromCxxs5Int32VyF"()
// RESULT:         [[VALUE:%.*]] = {{call|invoke}} {{.*}}i64 @{{.*}}returnPairByValue{{.*}}()
// RESULT:         store i64 [[VALUE]], ptr %{{.*}}
public func returnFromCxx() -> Int32 {
  return returnPairByValue().first
}

// A Swift closure called from C++ receives an argument in a register, stores it
// to memory, and destroys it.
// CALLBACK-LABEL: define {{.*}}void @"$s4main16passClosureToCxxyyF{{.*}}To"(
// CALLBACK-SAME:    i64 [[ARG:%[^)]+]])
// CALLBACK:         store i64 [[ARG]], ptr [[PARAM:%[^,]+]]
// CALLBACK:         {{call|invoke}} {{.*}}@{{.*}}TrivialABIPairD{{.*}}(ptr [[PARAM]])
public func passClosureToCxx() {
  takePairCallback { pair in _ = pair.first }
}

// A Swift closure called from C++ returns its result in a register, loaded from
// memory.
// PRODUCER-LABEL: define {{.*}}i64 @"$s4main22returnFromClosureToCxxyyF{{.*}}To"()
// PRODUCER:         [[VALUE:%.*]] = load i64, ptr %{{.*}}
// PRODUCER-NEXT:    ret i64 [[VALUE]]
public func returnFromClosureToCxx() {
  takePairProducer { TrivialABIPair(3, 4) }
}
