// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -sil-verify-all -verify \
// RUN:   -module-name test %s | %FileCheck %s

// REQUIRES: objc_interop

import Foundation

// The `NSError?` slot passed to an imported method's `NSError **` parameter starts out as `nil`,
// and after the call it's taken on the error path.

// CHECK-LABEL: sil hidden [stack_protection] @$s4test10removeItem_2atySo13NSFileManagerC_SStKF :
// CHECK:       [[SLOT:%.*]] = alloc_stack [dynamic_lifetime] $Optional<NSError>
// CHECK-NEXT:  inject_enum_addr [[SLOT]], #Optional.none!enumelt
// CHECK:       bb2:
// CHECK-NEXT:  [[ERR:%.*]] = load [[SLOT]]
// CHECK-NOT:   retain_value
// CHECK:       release_value [[ERR]]
// CHECK:       throw
// CHECK-LABEL: } // end sil function
func removeItem(_ fm: FileManager, at path: String) throws {
  try fm.removeItem(atPath: path)
}

func contents(of path: String) throws -> String {
  return try String(contentsOfFile: path, encoding: .utf8)
}

func update(_ p: AutoreleasingUnsafeMutablePointer<NSObject?>) {}

// The value written back from an `AutoreleasingUnsafeMutablePointer` doesn't extend the lifetime
// of the variable it's written into.
// CHECK-LABEL: sil hidden [stack_protection] @$s4test21consumeAfterWritebackSo8NSObjectCSgyF :
// CHECK:       [[ACCESS:%.*]] = begin_access [deinit] [static]
// CHECK-NEXT:  [[X:%.*]] = load [[ACCESS]]
// CHECK-NOT:   retain_value
// CHECK:       return [[X]]
// CHECK-LABEL: } // end sil function
func consumeAfterWriteback() -> NSObject? {
  var x: NSObject? = nil
  update(&x)
  return consume x
}

func reinitAfterWriteback(_ y: NSObject) -> NSObject? {
  var x: NSObject? = nil
  update(&x)
  _ = consume x
  x = y
  return x
}
// RUN: %target-swift-frontend -enable-sil-opaque-values -emit-sil -enable-lifetime-resolution -sil-verify-all -verify -module-name test %s > /dev/null
