// RUN: %target-swift-emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -module-name main %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name main %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -O -module-name main %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name main %s -o /dev/null

// Under opaque values, assigning a tuple rebuilds it from its flattened leaves.
// A nested tuple must be rebuilt with its nesting, and an empty tuple element,
// which has no leaves, must be rebuilt from nothing.

struct Nested {
  var t: (Int, (Int, Int))
}

// CHECK-LABEL: sil hidden [ossa] [opaque] @$s4main6assignyyAA6NestedVzF :
// CHECK:         [[INNER:%.*]] = tuple (%{{.*}} : $Int, %{{.*}} : $Int)
// CHECK:         [[OUTER:%.*]] = tuple (%{{.*}} : $Int, [[INNER]] : $(Int, Int))
// CHECK:         assign [[OUTER]] to
// CHECK:       } // end sil function '$s4main6assignyyAA6NestedVzF'
func assign(_ n: inout Nested) {
  n.t = (1, (2, 3))
}

struct WithEmpty {
  var t: (Int, ())
}

// CHECK-LABEL: sil hidden [ossa] [opaque] @$s4main11assignEmptyyyAA04WithC0VzF :
// CHECK:         [[EMPTY:%.*]] = tuple ()
// CHECK:         [[OUTER:%.*]] = tuple (%{{.*}} : $Int, [[EMPTY]] : $())
// CHECK:         assign [[OUTER]] to
// CHECK:       } // end sil function '$s4main11assignEmptyyyAA04WithC0VzF'
func assignEmpty(_ w: inout WithEmpty) {
  w.t = (1, ())
}

// Non-trivial leaves: the owned String is forwarded into the rebuilt tuple.
struct Owned {
  var t: (String, (), (Int, String))
  init(t: (String, (), (Int, String))) { self.t = t }
}

func assignOwned(_ o: inout Owned, _ s: String) {
  o.t = (s, (), (1, s))
}

// Synthesized setters of nested tuple properties.
struct Matrix {
  var m: ((Double, Double), (Double, Double))
}

func setMatrix(_ x: inout Matrix) {
  x.m = ((1, 0), (0, 1))
}

// Local variables and class properties.
final class Box {
  var t: (Int, (String, ())) = (0, ("", ()))
}

func locals(_ b: Box) -> (Int, (Int, Int)) {
  var v: (Int, (Int, Int)) = (0, (0, 0))
  v = (4, (5, 6))
  b.t = (1, ("one", ()))
  return v
}

// Generic leaves are address-only under lowered addresses.
struct Generic<T> {
  var t: (T, (T, ()))
}

func assignGeneric<T>(_ g: inout Generic<T>, _ a: T, _ b: T) {
  g.t = (a, (b, ()))
}
