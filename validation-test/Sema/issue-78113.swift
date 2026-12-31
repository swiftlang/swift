// rdar://141296118 (https://github.com/swiftlang/swift/issues/78113)
// RUN: %target-typecheck-verify-swift -language-mode 5
// RUN: %target-typecheck-verify-swift -language-mode 6

func takingAnOptionalClosure(closure: (() -> Void)?) {}
func someFunc() {}

func someOtherFunc() {
  let a = false ? someFunc : nil
  takingAnOptionalClosure(closure: a)
  takingAnOptionalClosure(closure: false ? someFunc : nil)
}

func stepForward(_ input: Int) -> Int {
  return input + 1
}

func stepBackward(_ input: Int) -> Int {
  return input - 1
}

func chooseStepFunction(backward: Bool) -> (Int) -> Int {
  backward ? stepBackward : stepForward
}

func test(f: @escaping @Sendable (Int) -> Int) {
  let _: (Int) -> Int = true ? f : f
}
