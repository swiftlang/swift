// RUN: %target-run-simple-swift(-Xfrontend -enable-sil-opaque-values -Xfrontend -sil-verify-all) | %FileCheck %s
// RUN: %target-run-simple-swift(-O -Xfrontend -enable-sil-opaque-values) | %FileCheck %s
// RUN: %target-run-simple-swift | %FileCheck %s

// REQUIRES: executable_test

// Reabstraction thunks that wrap an address-only argument in an Optional must
// copy the argument and destroy the copy exactly once. The verifier cannot see
// a leak or a double destroy, so count the live objects instead. Counting
// rather than printing from deinit keeps the check independent of when the
// optimizer shortens lifetimes.

var live = 0

final class Token {
  init() { live += 1 }
  deinit { live -= 1 }
}

func takesOptionalAny(_ x: Any?) -> Int { return x == nil ? 0 : 1 }
func takesOptionalGeneric<T>(_ x: T?) -> Int { return x == nil ? 0 : 1 }

func viaGeneric<T>(_ value: T) -> Int {
  let convert: (T) -> Int = takesOptionalGeneric
  return convert(value)
}

func test() {
  // `Any` -> `Any?`
  let convert: (Any) -> Int = takesOptionalAny
  print(convert(Token()), convert(Token()), convert(7))
  // `T` -> `T?`, with an object and a value type
  print(viaGeneric(Token()), viaGeneric("s"))
}

// CHECK: 1 1 1
// CHECK-NEXT: 1 1
// CHECK-NEXT: live 0
test()
print("live", live)
