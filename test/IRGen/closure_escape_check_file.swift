// RUN: %target-swift-frontend -primary-file %s -module-name main -emit-ir | %FileCheck %s
// RUN: %target-swift-frontend -primary-file %s -module-name main -emit-ir -O | %FileCheck %s --check-prefix=OPT

// The check that a closure passed to withoutActuallyEscaping did not escape
// names its file by the file's #fileID string.

// CHECK-DAG: [[FILE:@"\.str\.36\.main/closure_escape_check_file\.swift"]] = {{.*}} c"main/closure_escape_check_file.swift\00"
// OPT: [[FILE:@\.str\.0\.]] = {{.*}} [1 x i8] zeroinitializer

// CHECK-LABEL: define hidden swiftcc { ptr, ptr } @"$s4main9letEscape1fyycyyXE_tF"
// CHECK:         call zeroext i1 @swift_isEscapingClosureAtFileLocation(ptr {{%.*}}, ptr [[FILE]], i32 36, i32 [[@LINE+4]], i32 {{[0-9]+}}, i32 {{[0-9]+}})
// OPT-LABEL: define hidden swiftcc { ptr, ptr } @"$s4main9letEscape1fyycyyXE_tF"
// OPT:         call zeroext i1 @swift_isEscapingClosureAtFileLocation(ptr {{%.*}}, ptr {{(nonnull )?}}[[FILE]], i32 0, i32 [[@LINE+2]], i32 {{[0-9]+}}, i32 {{[0-9]+}})
func letEscape(f: () -> ()) -> () -> () {
  return withoutActuallyEscaping(f) { return $0 }
}
