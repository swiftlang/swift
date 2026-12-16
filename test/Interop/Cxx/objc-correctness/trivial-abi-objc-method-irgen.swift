// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-ir -Onone -I %t/Inputs -cxx-interoperability-mode=default %t/test.swift -module-name test | %FileCheck %s

// REQUIRES: objc_interop
// REQUIRES: PTRSIZE=64

// Swift passes and receives a C++ class with the trivial_abi attribute in a
// register when it calls an ObjC method, although the class is address-only in
// Swift.

//--- Inputs/module.modulemap

module PairSource {
  header "header.h"
  requires cplusplus
  export *
}

//--- Inputs/header.h

#import <Foundation/Foundation.h>

// 8 bytes, so that it is passed and returned in a single 64-bit register.
struct __attribute__((trivial_abi)) TrivialABIPair {
  int first;
  int second;
  TrivialABIPair(int first, int second);
  TrivialABIPair(const TrivialABIPair &other);
  ~TrivialABIPair();
};

@interface PairSource : NSObject
- (void)consumeValue:(TrivialABIPair)value __attribute__((swift_name("consume(_:)")));
- (TrivialABIPair)produceValue __attribute__((swift_name("produce()")));
@end

//--- test.swift

import PairSource

// CHECK-LABEL: define {{.*}}void @"$s4test8passPair{{[^"]*}}"(
// CHECK:         [[VALUE:%.*]] = load i64, ptr %{{.*}}
// CHECK:         call void @objc_msgSend({{.*}}, i64 [[VALUE]])
public func passPair(_ source: PairSource) {
  source.consume(TrivialABIPair(1, 2))
}

// CHECK-LABEL: define {{.*}} @"$s4test11receivePair{{[^"]*}}"(
// CHECK:         [[VALUE:%.*]] = call i64 @objc_msgSend(
// CHECK:         store i64 [[VALUE]], ptr %{{.*}}
public func receivePair(_ source: PairSource) -> Int32 {
  return source.produce().first
}
