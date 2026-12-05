// Warnings that are ignored with '@diagnose' are still emitted into SARIF,
// carrying an in-source suppression. Warnings that are not ignored carry no
// suppression, and '@diagnose(..., as: error)' promotes them to errors.

// RUN: %empty-directory(%t)
// RUN: not %target-swift-frontend -typecheck -Waudit DeprecatedDeclaration -serialize-diagnostics=sarif -serialize-diagnostics-path %t/diags.sarif %s
// RUN: %sarif-diff %S/Inputs/expected-sarif/sarif-diagnostics-diagnose-suppression.sarif < %t/diags.sarif

// REQUIRES: swift_sarif

@available(*, deprecated)
func bar() -> [Int] { return [1,2,3] }

// Promoted to an error: no suppression.
@diagnose(DeprecatedDeclaration, as: error)
func foo() -> [Int] {
    return bar()
}

// Ignored: a suppressed result, suppressed in source by '@diagnose'.
@diagnose(DeprecatedDeclaration, as: ignored)
func baz() -> [Int] {
    return bar()
}

// Unannotated: an ordinary, unsuppressed warning.
func qux() -> [Int] {
    return bar()
}
