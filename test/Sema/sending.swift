// RUN: %target-typecheck-verify-swift -strict-concurrency=complete -enable-experimental-feature SendingArgsAndResults

// REQUIRES: concurrency
// REQUIRES: swift_feature_SendingArgsAndResults

// README: This test makes sure that we error when sending is placed in the
// wrong place with respect to ownership modifiers.

func test_good(_ x: sending Int) {}

func test_consuming_after_sending(_ x: sending consuming Int) {} // expected-error {{'sending' must be placed after specifier 'consuming'}}

func test_inout_after_sending(_ x: sending inout Int) {} // expected-error {{'sending' must be placed after specifier 'inout'}}

func test_repeated_sending(_ x: sending sending Int) {} // expected-error {{parameter may have at most one 'sending' specifier}}

func test_repeated_sending_mixed(_ x: sending consuming sending inout Int) {}
// expected-error @-1 {{'sending' must be placed after specifier 'consuming'}}
// expected-error @-2 {{parameter may have at most one 'sending' specifier}}
// expected-error @-3 {{parameter may have at most one of the 'inout', 'borrowing', or 'consuming' specifiers}}

// Just until we get the results setup.
func test_sending_result_in_tuple() -> (sending Int, Int) {}
// expected-error @-1 {{'sending' cannot be applied to tuple elements}}

// https://github.com/swiftlang/swift/issues/74846

func test_good_returns_sending_opaque() -> sending (some Equatable) { 0 }
func test_good_returns_sending_opaque_in_tuple() -> sending (some Equatable, Int) { (0, 0) }

// Make sure that explicit result with and without `sending` is always respected.
func test_conversions() {
    class NS {}

    let fn = { () -> sending NS in NS() }

    let _: () -> sending NS = fn // Ok
    let _: () -> sending NS = { () -> NS in NS() }
    // expected-warning@-1 {{converting a value of type '() -> NS' to type '() -> sending NS' risks causing data races; this is an error in the Swift 6 language mode}}
    // expected-note@-2 {{converting a function typed value without a sending result as one with risks allowing actor-isolated values to escape their isolation domain through a result of an invocation of value}}
}
