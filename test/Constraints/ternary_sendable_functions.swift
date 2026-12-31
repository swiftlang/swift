// RUN: %target-typecheck-verify-swift -language-mode 5 -enable-upcoming-feature InferSendableFromCaptures -solver-enable-promote-supertypes
// RUN: %target-typecheck-verify-swift -language-mode 6 -solver-enable-promote-supertypes

// REQUIRES: swift_feature_InferSendableFromCaptures

func action() {}
func takeOptional(_: (() -> Void)?) {}

// https://github.com/swiftlang/swift/issues/78113
func testArgument(condition: Bool) {
  takeOptional(condition ? action : nil)
  takeOptional(condition ? nil : action)
}

// https://github.com/swiftlang/swift/issues/82886
let _: (() -> Void)? = true ? action : nil

// https://github.com/swiftlang/swift/issues/78753
func testSendableValue(condition: Bool, value: @escaping @Sendable (Int) -> Int) {
  let _: (Int) -> Int = condition ? value : value
}

// https://github.com/swiftlang/swift/issues/73199
let _: (@MainActor @Sendable () -> Void)? = true ? {} : nil
let _: (@Sendable () -> Void)? = true ? {} : nil
let _: (@MainActor () -> Void)? = true ? {} : nil
let _: @Sendable () -> Void = true ? {} : {}
