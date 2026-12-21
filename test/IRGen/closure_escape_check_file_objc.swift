// RUN: %target-swift-frontend -primary-file %s -module-name main -emit-ir -disable-objc-attr-requires-foundation-module | %FileCheck %s
// RUN: %target-swift-frontend -primary-file %s -module-name main -emit-ir -disable-objc-attr-requires-foundation-module -O | %FileCheck %s --check-prefix=OPT

// REQUIRES: objc_interop

// The check that a closure passed as @noescape to Objective-C did not escape
// names its file by the file's #fileID string.

// CHECK-DAG: [[FILE:@"\.str\.41\.main/closure_escape_check_file_objc\.swift"]] = {{.*}} c"main/closure_escape_check_file_objc.swift\00"
// OPT: [[FILE:@\.str\.0\.]] = {{.*}} [1 x i8] zeroinitializer

@objc protocol Escaper {
  @objc func run(_ body: () -> ())
}

// CHECK-LABEL: define hidden swiftcc void @"$s4main4pass_2toyyyXE_AA7Escaper_ptF"
// CHECK:         call zeroext i1 @swift_isEscapingClosureAtFileLocation(ptr {{%.*}}, ptr [[FILE]], i32 41, i32 [[@LINE+4]], i32 15, i32 1)
// OPT-LABEL: define hidden swiftcc void @"$s4main4pass_2toyyyXE_AA7Escaper_ptF"
// OPT:         call zeroext i1 @swift_isEscapingClosureAtFileLocation(ptr {{%.*}}, ptr {{(nonnull )?}}[[FILE]], i32 0, i32 [[@LINE+2]], i32 15, i32 1)
func pass(_ body: () -> (), to escaper: Escaper) {
  escaper.run(body)
}
