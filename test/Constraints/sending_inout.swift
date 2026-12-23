// RUN: %target-swift-frontend -typecheck %s -verify -verify-additional-prefix swift-5-
// RUN: %target-swift-frontend -typecheck -swift-version 6 %s -verify -verify-additional-prefix swift-6-

// Sending mismatches under exact matching cannot be bridged by a conversion,
// so they are always errors.
// See https://github.com/swiftlang/swift/issues/95297.

func modifyResult(_ v: inout () -> Int) {
  v = { 0 }
}

var sendingResult: () -> sending Int = { 42 } // expected-note {{change variable type to '() -> Int' if it doesn't need to be declared as '() -> sending Int'}}
modifyResult(&sendingResult) // expected-error {{inout argument could be set to a value with a type other than '() -> sending Int'; use a value declared as type '() -> Int' instead}}

func modifyParam(_ v: inout (Int) -> Void) {
  v = { _ in }
}

var sendingParam: (sending Int) -> Void = { _ in } // expected-note {{change variable type to '(Int) -> Void' if it doesn't need to be declared as '(sending Int) -> Void'}}
modifyParam(&sendingParam) // expected-swift-5-warning {{converting a value of type '(sending Int) -> Void' to type '(Int) -> Void' risks causing data races; this is an error in the Swift 6 language mode}} expected-swift-6-error {{converting a value of type '(sending Int) -> Void' to type '(Int) -> Void' risks causing data races}} expected-note {{converting a function typed value with a sending parameter to one without risks allowing actor-isolated values to escape their isolation domain as an argument to an invocation of value}} expected-error {{inout argument could be set to a value with a type other than '(sending Int) -> Void'; use a value declared as type '(Int) -> Void' instead}}
