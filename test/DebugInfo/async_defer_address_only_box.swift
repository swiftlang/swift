// RUN: %target-swift-frontend -emit-sil -Onone -g %s | %FileCheck %s

// A noncopyable let of an address-only type, captured by a sending closure,
// lives in a box that is destroyed before the await in the defer. The
// debug_value that MovedAsyncVarDebugInfoPropagator adds after that await is
// killed, and its undef must be an address with an op_deref, as the SIL
// verifier requires.

// REQUIRES: concurrency

struct NC: ~Copyable {
  var x: Any = 0
}

func stop() async {}
func run(_ body: sending @escaping () -> Void) {}

// CHECK-LABEL: sil hidden @$s{{.*}}1fyyYaF :
// CHECK:         debug_value undef : $*NC, let, (name "value", loc {{.*}}), type $NC, expr op_deref
// CHECK-LABEL: } // end sil function '$s{{.*}}1fyyYaF'
func f() async {
  defer { await stop() }
  let value = NC()
  run { _ = value.x }
}
