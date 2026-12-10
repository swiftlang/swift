// rdar://195139740
// RUN: %target-typecheck-verify-swift

@freestanding(expression)
macro expect<R>(
  performing expression: () throws -> R,
  throws errorMatcher: (any Error) throws -> Bool
) -> (any Error)? = #externalMacro(module: "TestingMacros", type: "ExpectThrowsMacro")
// expected-warning@-4 {{external macro implementation type 'TestingMacros.ExpectThrowsMacro' could not be found for macro 'expect(performing:throws:)'; plugin for module 'TestingMacros' not found}}

@freestanding(expression)
macro expect<R>(
  performing expression: () async throws -> R,
  throws errorMatcher: (any Error) async throws -> Bool
) -> (any Error)? = #externalMacro(module: "TestingMacros", type: "ExpectThrowsMacro")
// expected-warning@-4 {{external macro implementation type 'TestingMacros.ExpectThrowsMacro' could not be found for macro 'expect(performing:throws:)'; plugin for module 'TestingMacros' not found}}

enum MyConfigError: Error {
  case evaluationFailed(String, String)
}

func loadConfig() throws {}

func testExpectThrows() throws {
  #expect { // expected-error {{failed to produce diagnostic for expression; please submit a bug report}}
    try loadConfig()
  } throws: { error in
    if case MyConfigError.unsupportedFormat(found: 16, expected: 17, _) = error {
      // expected-error@-1 4 {{'_' can only appear in a pattern or on the left side of an assignment}}
      return true
    }
    return false
  }
}
