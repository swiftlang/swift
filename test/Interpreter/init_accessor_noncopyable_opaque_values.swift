// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O) | %FileCheck %s
// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test

// Init accessors that initialize several noncopyable properties: each value
// is made once and dropped once, in every mode.

var live = 0
struct Resource: ~Copyable {
  var id: Int
  init(_ id: Int) { self.id = id; live += 1; print("make", id) }
  deinit { live -= 1; print("drop", id) }
}
struct Pair: ~Copyable {
  var _a: Resource
  var _b: Resource
  var both: (Int, Int) {
    @storageRestrictions(initializes: _a, _b)
    init { _a = Resource(newValue.0); _b = Resource(newValue.1) }
    get { (_a.id, _b.id) }
  }
  init(a: Int, b: Int) { self.both = (a, b) }
}
struct Generic<T>: ~Copyable {
  var _a: Resource
  var _t: T
  var both: (Int, T) {
    @storageRestrictions(initializes: _a, _t)
    init { _a = Resource(newValue.0); _t = newValue.1 }
    get { (_a.id, _t) }
  }
  init(a: Int, t: T) { self.both = (a, t) }
}
do {
  let p = Pair(a: 1, b: 2)
  print(p.both)
  let g = Generic(a: 3, t: "three")
  print(g.both)
}
print("live:", live)

// CHECK:      make 1
// CHECK-NEXT: make 2
// CHECK-NEXT: (1, 2)
// CHECK-NEXT: make 3
// CHECK-NEXT: (3, "three")
// CHECK-NEXT: drop 3
// CHECK-NEXT: drop 1
// CHECK-NEXT: drop 2
// CHECK-NEXT: live: 0
