// RUN: %target-typecheck-verify-swift -Waudit DeprecatedDeclaration -Waudit StrictMemorySafety

@available(*, deprecated)
func bar() -> [Int] { return [1,2,3] }

@diagnose(DeprecatedDeclaration, as: error)
func foo() -> [Int] {
    return bar() // expected-error {{'bar()' is deprecated}}
}

@diagnose(DeprecatedDeclaration, as: ignored)
func baz() -> [Int] {
    return bar() // expected-suppressed-warning {{'bar()' is deprecated}}
}

// StrictMemorySafety warnings are ignored by default, so they should show up as suppressed warnings.
func unsafeOp(p: UnsafePointer<UInt8>) {
  let _ = p[0]  // expected-suppressed-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-suppressed-note@-1:11 {{reference to parameter 'p' involves unsafe type 'UnsafePointer<UInt8>'}}
}

// `as: warning` should turn the StrictMemorySafety warning into a non-suppressed warning.
@diagnose(StrictMemorySafety, as: warning)
func unsafeOpWarning(p: UnsafePointer<UInt8>) {
  let _ = p[0]  // expected-warning {{expression uses unsafe constructs but is not marked with 'unsafe'}}
  // expected-note@-1:11 {{reference to parameter 'p' involves unsafe type 'UnsafePointer<UInt8>'}}
}
