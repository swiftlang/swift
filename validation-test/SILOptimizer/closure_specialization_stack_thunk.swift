// RUN: %target-run-simple-swift(-O -Xfrontend -sil-verify-all)
// REQUIRES: executable_test

// See https://github.com/swiftlang/swift/issues/95901

import StdlibUnittest

func wrap(_ f: () -> Bool, _ g: () -> Bool?) -> Bool? {
  if f() { return g() }
  return wrap({ true }, f)
}

@inline(never)
func call(_ x: Bool, _ g: () -> Bool?) -> Bool? {
  wrap({ x }, g)
}

let tests = TestSuite("ClosureSpecialization")

tests.test("BorrowedStackCapture") {
  expectEqual(false, call(false) { nil })
  expectNil(call(true) { nil })
}

runAllTests()
