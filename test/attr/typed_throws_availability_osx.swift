// RUN: %swift -typecheck -verify -target %target-cpu-apple-macosx11 %s

// REQUIRES: OS=macosx

@available(macOS 99, *)
enum MyError: Error {
  case fail
}

@available(macOS 12, *)
func throwMyErrorBadly() throws(MyError) { }
// expected-error@-1{{'MyError' is only available in macOS 99 or newer}}

// The conformance of the thrown error type to 'Error' must be available too.

struct WillBeError { }

@available(macOS 99, *)
extension WillBeError: Error { }

func throwsWillBeError() throws(WillBeError) { }
// expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
// expected-note@-2{{add '@available' attribute to enclosing global function}}

@available(macOS 99, *)
func guardedThrowsWillBeError() throws(WillBeError) { }

struct HasInit { // expected-note{{add '@available' attribute to enclosing struct}}
  init() throws(WillBeError) { }
  // expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
  // expected-note@-2{{add '@available' attribute to enclosing initializer}}
}

protocol P { // expected-note{{add '@available' attribute to enclosing protocol}}
  func requirement() throws(WillBeError)
  // expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
  // expected-note@-2{{add '@available' attribute to enclosing instance method}}
}

func takesFunction(_ fn: () throws(WillBeError) -> Void) { }
// expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
// expected-note@-2{{add '@available' attribute to enclosing global function}}

func returnsFunction() -> (() throws(WillBeError) -> Void)? { nil }
// expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
// expected-note@-2{{add '@available' attribute to enclosing global function}}

var storedFunction: (() throws(WillBeError) -> Void)? = nil
// expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
// expected-note@-2{{add 'if #available' version check}}

func localFunctionType() { // expected-note{{add '@available' attribute to enclosing global function}}
  let fn: () throws(WillBeError) -> Void = { () throws(WillBeError) in }
  // expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
  // expected-note@-2{{add 'if #available' version check}}
  _ = fn
}

struct GenericError<T> { }

@available(macOS 99, *)
extension GenericError: Error where T: Equatable { }

func throwsGenericError<U: Equatable>(_: U.Type) throws(GenericError<U>) { }
// expected-warning@-1{{conformance of 'GenericError<T>' to 'Error' is only available in macOS 99 or newer}}
// expected-note@-2{{add '@available' attribute to enclosing global function}}

// The conformance of the thrown error type may be available while a conformance
// that it depends on is not.

struct Box<T> { }

extension Box: Error where T: Error { }

func throwsBox() throws(Box<WillBeError>) { }
// expected-warning@-1{{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
// expected-note@-2{{add '@available' attribute to enclosing global function}}

// An unavailable conformance is an error, not a warning.

struct NeverError { }

@available(*, unavailable)
// expected-note@-1 2 {{conformance of 'NeverError' to 'Error' has been explicitly marked unavailable here}}
extension NeverError: Error { }

func throwsNeverError() throws(NeverError) { }
// expected-error@-1{{conformance of 'NeverError' to 'Error' is unavailable}}

// A thrown error type that is itself unavailable is diagnosed on its own. Its
// conformance is not diagnosed a second time.

@available(macOS 99, *)
struct UnavailableError { }

@available(macOS 99, *)
extension UnavailableError: Error { }

func throwsUnavailableError() throws(UnavailableError) { }
// expected-error@-1{{'UnavailableError' is only available in macOS 99 or newer}}
// expected-note@-2{{add '@available' attribute to enclosing global function}}

// The caught error type of a 'do' statement is checked like any other type
// that is written in a function body.

@available(*, unavailable) // expected-note 2 {{'ExplicitlyUnavailableError' has been explicitly marked unavailable here}}
enum ExplicitlyUnavailableError: Error { case failed }

@available(*, deprecated, message: "use something else")
enum DeprecatedError: Error { case failed }

func doCatchErrorTypes() { // expected-note 5 {{add '@available' attribute to enclosing global function}}
  do throws(ExplicitlyUnavailableError) { throw .failed } catch { }
  // expected-error@-1 {{'ExplicitlyUnavailableError' is unavailable}}

  do throws(DeprecatedError) { throw .failed } catch { }
  // expected-warning@-1 {{'DeprecatedError' is deprecated: use something else}}

  do throws(MyError) { throw .fail } catch { }
  // expected-error@-1 {{'MyError' is only available in macOS 99 or newer}}
  // expected-note@-2 {{add 'if #available' version check}}

  do throws(Box<MyError>) { throw Box() } catch { }
  // expected-error@-1 {{'MyError' is only available in macOS 99 or newer}}
  // expected-note@-2 {{add 'if #available' version check}}

  // The conformance of the caught error type to 'Error' must be available too.

  do throws(WillBeError) { throw WillBeError() } catch { }
  // expected-warning@-1 {{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
  // expected-note@-2 {{add 'if #available' version check}}

  do throws(Box<WillBeError>) { throw Box() } catch { }
  // expected-warning@-1 {{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
  // expected-note@-2 {{add 'if #available' version check}}

  do throws(NeverError) { throw NeverError() } catch { }
  // expected-error@-1 {{conformance of 'NeverError' to 'Error' is unavailable}}

  if #available(macOS 99, *) {
    do throws(MyError) { throw .fail } catch { }
    do throws(WillBeError) { throw WillBeError() } catch { }
    do throws(Box<WillBeError>) { throw Box() } catch { }
  }

  // Statements in closures are checked separately.
  _ = {
    do throws(ExplicitlyUnavailableError) { throw .failed } catch { }
    // expected-error@-1 {{'ExplicitlyUnavailableError' is unavailable}}

    do throws(WillBeError) { throw WillBeError() } catch { }
    // expected-warning@-1 {{conformance of 'WillBeError' to 'Error' is only available in macOS 99 or newer}}
    // expected-note@-2 {{add 'if #available' version check}}
  }
}

@available(macOS 99, *)
func guardedDoCatchErrorTypes() {
  do throws(MyError) { throw .fail } catch { }
  do throws(WillBeError) { throw WillBeError() } catch { }
}
