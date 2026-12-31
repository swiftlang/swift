// rdar://166971606 (https://github.com/swiftlang/swift/issues/73199)
// RUN: %target-typecheck-verify-swift

let _: (@MainActor @Sendable () -> Void)? = true ? { } : nil // expected-warning {{converting non-Sendable function value to '@MainActor @Sendable () -> Void' may introduce data races}}
let _: (@Sendable () -> Void)? = true ? { } : nil // expected-warning {{converting non-Sendable function value to '@Sendable () -> Void' may introduce data races}}
let _: (@MainActor () -> Void)? = true ? { } : nil // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
let _: @Sendable () -> Void = true ? { } : { } // expected-warning {{converting non-Sendable function value to '@Sendable () -> Void' may introduce data races}}
