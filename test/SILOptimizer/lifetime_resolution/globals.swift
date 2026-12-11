// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -sil-verify-all -verify -module-name globals \
// RUN:   -Xllvm -sil-print-after=lifetime-resolution %s -o /dev/null 2>&1 \
// RUN:   | %FileCheck %s --check-prefixes=CHECK,SCRIPT --enable-var-scope
// RUN: %target-swift-frontend -emit-sil -enable-lifetime-resolution -sil-verify-all -verify -module-name globals \
// RUN:   -parse-as-library -Xllvm -sil-print-after=lifetime-resolution %s -o /dev/null 2>&1 \
// RUN:   | %FileCheck %s --check-prefixes=CHECK,LIBRARY --enable-var-scope

// Global variables are accessed through a separate address at each use, so LifetimeResolution
// resolves all of them together. Script mode addresses globals with `global_addr`, while library
// mode calls the global's addressor.

struct NC: ~Copyable {
  var k = 0
}

struct Pair: ~Copyable {
  var a = NC()
  var b = NC()
}

func borrow(_ v: borrowing NC) {}
func mutate(_ v: inout NC) {}

// Where the global is first initialized, it doesn't start out initialized: in top-level code, or
// in its lazy initializer.
// SCRIPT-LABEL: sil [ossa] [opaque] @{{main|__main_argc_argv}} :
// SCRIPT:         [[G:%.*]] = global_addr @$s7globals8globalNCAA0C0Vvp
// SCRIPT:         store {{%.*}} to [init] [[G]]
// LIBRARY-LABEL: sil private [global_init_once_fn] [ossa] [opaque] @$s7globals8globalNC_WZ :
// LIBRARY:         [[G:%.*]] = global_addr @$s7globals8globalNCAA0C0Vvp
// LIBRARY:         store {{%.*}} to [init] [[G]]
var globalNC = NC()
var globalPair = Pair()
let globalLetNC = NC()
var globalArray = [1]

// The global must still be initialized when the function exits, so nothing is taken from it.
// CHECK-LABEL: sil hidden [ossa] [opaque] @$s7globals11notConsumedyyF :
// CHECK-NOT:     load [take]
// CHECK:         load_borrow
// CHECK-NOT:     load [take]
// CHECK:         assign {{%.*}} to [reassign]
// CHECK-NOT:     load [take]
// CHECK-LABEL: } // end sil function '$s7globals11notConsumedyyF'
func notConsumed() {
  borrow(globalNC)
  _ = globalNC.k
  globalNC.k += 1
  mutate(&globalNC)
  globalNC = NC()
  borrow(globalPair.b)
  borrow(globalLetNC)
  globalArray.append(globalArray[0])
  _ = globalArray
}
