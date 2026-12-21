// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift | %FileCheck %s

// REQUIRES: executable_test

// Assigning nested tuples, including ones with empty tuple elements, and
// checking that owned leaves are neither leaked nor over-released.

final class Tracked {
  static var live = 0
  let name: String
  init(_ name: String) { self.name = name; Tracked.live += 1 }
  deinit { Tracked.live -= 1 }
}

struct S<T> {
  var nested: (Int, (Int, Int)) = (0, (0, 0))
  var empty: (Int, ()) = (0, ())
  var owned: (Tracked, (), (Int, Tracked))
  var generic: (T, (T, ()))
}

func test() {
  var s = S(owned: (Tracked("a"), (), (1, Tracked("b"))),
            generic: ("x", ("y", ())))
  s.nested = (1, (2, 3))
  s.empty = (4, ())
  s.owned = (Tracked("c"), (), (5, Tracked("d")))
  s.generic = ("p", ("q", ()))
  var local: (Int, (String, ())) = (0, ("", ()))
  local = (6, ("six", ()))
  print(s.nested, s.empty, s.owned.0.name, s.owned.2.0, s.owned.2.1.name,
        s.generic.0, s.generic.1.0, local)
  print("live:", Tracked.live)
}

test()
print("live after:", Tracked.live)

// CHECK: (1, (2, 3)) (4, ()) c 5 d p q (6, ("six", ()))
// CHECK-NEXT: live: 2
// CHECK-NEXT: live after: 0
