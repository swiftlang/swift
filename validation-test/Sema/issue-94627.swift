// rdar://193585221 (https://github.com/swiftlang/swift/issues/94627)
// RUN: %target-typecheck-verify-swift -swift-version 5

// Make sure that use of an unavailable overload in an element of a
// multi-statement closure other than the last one is diagnosed as
// unavailable instead of producing a fallback error.

struct Closed<Bound> {}

struct Half<Bound> {
  init(_ other: Closed<Bound>) {}
  @available(*, unavailable) // expected-note 2 {{'init(_:)' has been explicitly marked unavailable here}}
  init(_ other: Half<Bound>) {}
}

struct Obsoleted<Bound> {
  init(_ other: Closed<Bound>) {}
  @available(swift, obsoleted: 5.0) // expected-note {{'init(_:)' was obsoleted in Swift 5.0}}
  init(_ other: Obsoleted<Bound>) {}
}

func run(_ body: () -> Void) {}

func test(source: Half<Int>) {
  run {
    let converted = Half(source) // expected-error {{'init(_:)' is unavailable}}
    _ = converted
  }
}

func testObsoleted(source: Obsoleted<Int>) {
  run {
    let converted = Obsoleted(source) // expected-error {{'init(_:)' is unavailable}}
    _ = converted
  }
}

func testMiddleElement(source: Half<Int>) {
  run {
    _ = 0
    let converted = Half(source) // expected-error {{'init(_:)' is unavailable}}
    _ = converted
  }
}
