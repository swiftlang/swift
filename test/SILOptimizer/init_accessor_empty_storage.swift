// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name m %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name m %s -enable-sil-opaque-values | %FileCheck %s

// An init accessor whose `initializes` storage is `()` gives DI no element to
// track. Without a setter, assigning the property must call the init
// accessor, not a setter it doesn't have.

struct EmptyStorage {
  var _e: ()
  var e: () {
    @storageRestrictions(initializes: _e)
    init { _e = newValue }
    get { _e }
  }

  // CHECK-LABEL: sil hidden @$s1m12EmptyStorageVACycfC :
  // CHECK-NOT:     assign_or_init
  // CHECK:         function_ref @$s1m12EmptyStorageV1eytvi :
  // CHECK-NOT:     assign_or_init
  // CHECK:       } // end sil function '$s1m12EmptyStorageVACycfC'
  init() { self.e = () }
}
