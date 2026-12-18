// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-emit-silgen -I %t %t/test.swift -target %target-swift-5.5-abi-triple | %FileCheck %s
// REQUIRES: concurrency
// REQUIRES: objc_interop

// The importer gives an unprototyped completion handler, such as 'void (^)()'
// in Objective-C, no parameters, so the async method returns Void.

//--- module.modulemap
module ObjCProto {
  header "objc_proto.h"
  export *
}

//--- objc_proto.h
@protocol Doable
- (void)doItWithCompletion:(void (^)())completion;
@end

//--- test.swift
import ObjCProto

// CHECK-LABEL: sil hidden [ossa] @$s4test4callyySo6Doable_pYaF
// CHECK: objc_method {{.*}} #Doable.doIt!foreign
func call(_ d: any Doable) async {
  await d.doIt()
}

final class DoableWithAsync: Doable {
  // CHECK-LABEL: sil private [thunk] [ossa] @$s4test15DoableWithAsyncC4doItyyYaFTo
  func doIt() async {}
}
