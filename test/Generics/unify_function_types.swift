// RUN: %target-typecheck-verify-swift
// RUN: not %target-swift-frontend -typecheck -debug-generic-signatures %s 2>&1 | %FileCheck %s

struct G<T, U> {}

// CHECK: Generic signature: <T, U where T == () -> (), U == Never>
extension G where T == () -> (), T == () throws(U) -> () {}

// CHECK: Generic signature: <T, U where T == () throws -> (), U == any Error>
extension G where T == () throws -> (), T == () throws(U) -> () {}

extension G where T == () -> (), T == @MainActor () -> () {}
// expected-error@-1 {{no type for 'T' can satisfy both 'T == @MainActor () -> ()' and 'T == () -> ()'}}
