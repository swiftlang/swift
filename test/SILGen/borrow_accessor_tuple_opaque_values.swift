// RUN: %target-swift-frontend -emit-silgen -Xllvm -sil-print-types -enable-sil-opaque-values -sil-verify-all -module-name test %s | %FileCheck %s
// RUN: %target-swift-frontend -emit-sil -enable-sil-opaque-values -sil-verify-all -module-name test %s -o /dev/null
// RUN: %target-swift-frontend -emit-sil -sil-verify-all -module-name test %s -o /dev/null

// A borrow accessor returning a tuple keeps that tuple whole: the epilog block
// has a single argument holding the entire result, and it is not flattened to
// one argument per leaf the way an '@out' tuple is. The number of epilog
// arguments that SILGen expects has to agree with that, whatever the number of
// leaves in the tuple.

// The flattened leaf count is 2.
struct Pair {
  let t: (Int, Int)
  var v: (Int, Int) { borrow { t } }
}
// CHECK-LABEL: sil hidden [ossa] [opaque] @{{.*}} : $@convention(method) (Pair) -> @guaranteed (Int, Int) {
// CHECK:         return {{%.*}} : $(Int, Int)

// The '()' contributes no leaf, so the flattened count is 2 while the type has
// three elements.
struct Gap {
  let t: (Int, (), Int)
  var v: (Int, (), Int) { borrow { t } }
}
// CHECK-LABEL: sil hidden [ossa] [opaque] @{{.*}} : $@convention(method) (Gap) -> @guaranteed (Int, (), Int) {
// CHECK:         return {{%.*}} : $(Int, (), Int)

// The flattened leaf count is 0.
struct Empties {
  let t: ((), ())
  var v: ((), ()) { borrow { t } }
}
// CHECK-LABEL: sil hidden [ossa] [opaque] @{{.*}} : $@convention(method) (Empties) -> @guaranteed ((), ()) {
// CHECK:         return {{%.*}} : $((), ())

// Nested tuples.
struct Nested {
  let t: (Int, (Int, Int))
  var v: (Int, (Int, Int)) { borrow { t } }
}
// CHECK-LABEL: sil hidden [ossa] [opaque] @{{.*}} : $@convention(method) (Nested) -> @guaranteed (Int, (Int, Int)) {
// CHECK:         return {{%.*}} : $(Int, (Int, Int))

// Control: the flattened leaf count happens to be 1, which is what a whole
// result counts as.
struct Trailing {
  let t: (Int, ())
  var v: (Int, ()) { borrow { t } }
}
// CHECK-LABEL: sil hidden [ossa] [opaque] @{{.*}} : $@convention(method) (Trailing) -> @guaranteed (Int, ()) {
// CHECK:         return {{%.*}} : $(Int, ())

// A class base, which goes through a reference rather than a value.
final class Box {
  let t: (Int, Int) = (1, 2)
  var v: (Int, Int) { borrow { t } }
}

// Callers use the borrowed tuple.
func readPair(_ s: borrowing Pair) -> Int { s.v.0 + s.v.1 }
func readGap(_ s: borrowing Gap) -> Int { s.v.0 + s.v.2 }
func readNested(_ s: borrowing Nested) -> Int { s.v.1.0 }
func readBox(_ b: Box) -> Int { b.v.1 }
