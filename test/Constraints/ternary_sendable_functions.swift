// RUN: %target-typecheck-verify-swift -language-mode 5 -enable-upcoming-feature InferSendableFromCaptures
// RUN: %target-typecheck-verify-swift -language-mode 6

// REQUIRES: swift_feature_InferSendableFromCaptures

func first() {}
func second() {}

struct Item {
  func run() {}
  static func all() {}
}

func take(_: @escaping () -> Void) {}
func takeOptional(_: (() -> Void)?) {}

struct SendableResult {}
struct PlainResult {}

func overloaded(_: (@Sendable () -> Void)?) -> SendableResult { .init() }
func overloaded(_: (() -> Void)?) -> PlainResult { .init() }

func overloadedWithAny(_: Any?) -> SendableResult { .init() }
func overloadedWithAny(_: (() -> Void)?) -> PlainResult { .init() }

func identity<T>(_ value: T) -> T { value }

func test(
  condition: Bool,
  item: Item,
  sendable: @escaping @Sendable () -> Void,
  plain: @escaping () -> Void
) {
  // The names of the functions are '@Sendable', and the parameters are not.
  takeOptional(condition ? first : nil)
  takeOptional(condition ? nil : first)
  takeOptional(condition ? item.run : nil)
  takeOptional(condition ? Item.all : nil)
  takeOptional(condition ? sendable : nil)
  takeOptional(condition ? first : condition ? second : nil)
  take(condition ? first : second)
  take(condition ? first : {})
  take(condition ? sendable : sendable)

  let _: () -> Void = condition ? first : second
  let _: (() -> Void)? = condition ? first : nil
  let _: () -> Void = identity(first)

  // If one side is not '@Sendable', the type of the ternary is not either.
  take(condition ? first : plain)
  takeOptional(condition ? plain : nil)

  // The '@Sendable' overload is better if the argument is '@Sendable'.
  let _: SendableResult = overloaded(first)
  let _: SendableResult = overloaded(condition ? first : nil)
  let _: PlainResult = overloaded(condition ? plain : nil)
  // A function type is better than 'Any?'.
  let _: PlainResult = overloadedWithAny(condition ? first : nil)
}
