// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %llvm-profdata merge %t/inconsistent.proftext -o %t/default.profdata

// RUN: %target-swift-frontend %t/main.swift -profile-use=%t/default.profdata -emit-sorted-sil -emit-sil -module-name pgo_inconsistent -o - | %FileCheck %s
// RUN: %target-swift-frontend %t/main.swift -profile-use=%t/default.profdata -O -emit-ir -module-name pgo_inconsistent -o /dev/null

// Profiles are not guaranteed to be consistent, e.g. non-atomic counter
// updates in multi-threaded code can lose increments. Check that a guard body
// count which exceeds the function entry count doesn't underflow when computing
// the count of the code following the guard (rdar://194716618).

// CHECK-LABEL: sil @$s16pgo_inconsistent9guardFuncySiAA3BoxVF : {{.*}} !function_entry_count(1) {
// CHECK:         switch_enum {{.*}} !case_count(0), {{.*}} !case_count(5)
// CHECK:       } // end sil function '$s16pgo_inconsistent9guardFuncySiAA3BoxVF'

//--- main.swift
public struct Box { var value: Int? }

public func guardFunc(_ box: Box) -> Int {
  guard let value = box.value else { return -1 }
  return value + 1
}

//--- inconsistent.proftext
$s16pgo_inconsistent9guardFuncySiAA3BoxVF
0
2
1
5

