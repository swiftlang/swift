// RUN: %target-run-simple-swift | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all) | %FileCheck %s

// REQUIRES: executable_test

final class Tracker {
    deinit { print("deinit") }
}

struct Holder {
    var tracker = Tracker()

    consuming func detach() -> Int { 1 }
}

func detach(_ holder: consuming Holder?) -> Int? {
    holder?.detach()
}

// CHECK: deinit
// CHECK-NEXT: 1
print(detach(Holder()) ?? -1)

// CHECK-NEXT: -1
print(detach(nil) ?? -1)
