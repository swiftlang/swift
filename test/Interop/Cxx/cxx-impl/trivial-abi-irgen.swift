// Verifies that a `@cxx @implementation` function or method taking or
// returning a C++ class with the trivial_abi attribute receives the argument
// and returns the result in a register, as C++ callers pass them, although the
// class is address-only in Swift.

// RUN: %target-swift-emit-ir \
// RUN:   -cxx-interoperability-mode=default \
// RUN:   -enable-experimental-feature CxxImplementation \
// RUN:   -I %S/Inputs \
// RUN:   %s | %FileCheck %s

// REQUIRES: swift_feature_CxxImplementation
// REQUIRES: PTRSIZE=64
// REQUIRES: CPU=x86_64 || CPU=arm64 || CPU=arm64e || CPU=aarch64
// The MSVC ABI returns these classes indirectly.
// UNSUPPORTED: OS=windows-msvc

import TrivialABI

// int takesPair(TrivialABIPair pair);
// The argument is stored to memory, and destroyed by the callee.
// CHECK-LABEL: define{{.*}} i32 @_Z9takesPair14TrivialABIPair(
// CHECK-SAME:    i64 [[ARG:%[^)]+]])
// CHECK:         store i64 [[ARG]], ptr [[PARAM:%[^,]+]]
// CHECK:         {{call|invoke}} {{.*}}@_ZN14TrivialABIPairD{{1|2}}Ev(ptr [[PARAM]])
// CHECK:         ret i32
@cxx @implementation
public func takesPair(_ pair: TrivialABIPair) -> Int32 { return pair.first }

// TrivialABIPair returnsPair(int value);
// CHECK-LABEL: define{{.*}} i64 @_Z11returnsPairi(
// CHECK:         [[VALUE:%.*]] = load i64, ptr %{{.*}}
// CHECK-NEXT:    ret i64 [[VALUE]]
@cxx @implementation
public func returnsPair(_ value: Int32) -> TrivialABIPair {
  return TrivialABIPair(value, value)
}

extension PairBox {
  // int PairBox::take(TrivialABIPair pair) const;
  // `this` first, then the argument.
  // CHECK-LABEL: define{{.*}} i32 @_ZNK7PairBox4takeE14TrivialABIPair(
  // CHECK-SAME:    ptr %0, i64 [[ARG:%[^)]+]])
  // CHECK:         store i64 [[ARG]], ptr [[PARAM:%[^,]+]]
  // CHECK:         {{call|invoke}} {{.*}}@_ZN14TrivialABIPairD{{1|2}}Ev(ptr [[PARAM]])
  // CHECK:         ret i32
  @unsafe @cxx @implementation
  public func take(_ pair: TrivialABIPair) -> Int32 { return base + pair.first }

  // TrivialABIPair PairBox::produce() const;
  // CHECK-LABEL: define{{.*}} i64 @_ZNK7PairBox7produceEv(ptr %0)
  // CHECK:         [[VALUE:%.*]] = load i64, ptr %{{.*}}
  // CHECK-NEXT:    ret i64 [[VALUE]]
  @unsafe @cxx @implementation
  public func produce() -> TrivialABIPair { return TrivialABIPair(base, base) }
}
