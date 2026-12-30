// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -typecheck -verify -I %t/Inputs %t/test.swift -enable-experimental-feature CollectionLiteralsWithOwnership
// RUN: %target-swift-frontend -dump-ast -I %t/Inputs %t/test.swift -enable-experimental-feature CollectionLiteralsWithOwnership -DNO_ERRORS | %FileCheck %t/test.swift --check-prefix=OWNERSHIP
// RUN: %target-swift-frontend -dump-ast -I %t/Inputs %t/test.swift -DNO_ERRORS | %FileCheck %t/test.swift --check-prefix=ORIGINAL
// RUN: %target-swift-synthesize-interface -module-name Options -I %t/Inputs -o - | %FileCheck %t/test.swift --check-prefix=INTERFACE

// REQUIRES: swift_feature_CollectionLiteralsWithOwnership
// REQUIRES: OS=macosx

// Imported option sets conform to ExpressibleByConsumingArrayLiteral, using
// SetAlgebra's initializer. The synthesized conformance is only available where
// the protocol is, but array literals use the initializer, which is available
// everywhere, so they use it with the default deployment target, which
// predates the protocol.

//--- Inputs/module.modulemap
module Options {
  header "options.h"
  export *
}

//--- Inputs/options.h
typedef enum __attribute__((flag_enum, enum_extensibility(open))) Opts : unsigned {
  OptsA = 1 << 0,
  OptsB = 1 << 1,
  OptsC = 1 << 2
} Opts;

//--- test.swift
import Options

// The generated interface doesn't show the conformance, whose availability an
// inheritance clause can't express.
// INTERFACE: public struct Opts : OptionSet, @unchecked Sendable {

// OWNERSHIP-LABEL: func_decl{{.*}}"constant()"
// OWNERSHIP: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
// ORIGINAL-LABEL: func_decl{{.*}}"constant()"
// ORIGINAL: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteral:)
func constant() -> Opts { [.A, .C] }

// OWNERSHIP-LABEL: func_decl{{.*}}"variable(_:)"
// OWNERSHIP: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func variable(_ x: Opts) -> Opts { [x, .B] }

func take(_ o: Opts) {}

// OWNERSHIP-LABEL: func_decl{{.*}}"argument()"
// OWNERSHIP: array_expr{{.*}}initializer="Swift.(file).SetAlgebra extension.init(arrayLiteralCapacity:initializingByAppendingWith:)
func argument() { take([.B]) }

// Uses of the conformance itself are limited to where the protocol is
// available.
@available(SwiftStdlib 6.6, *)
func takesConsuming<T: ExpressibleByConsumingArrayLiteral>(_: T.Type) {}

@available(SwiftStdlib 6.6, *)
func available() {
  takesConsuming(Opts.self)
  _ = (Opts.self as Any) is any ExpressibleByConsumingArrayLiteral.Type
}

#if !NO_ERRORS
func unavailable() {
  // expected-note@-1 {{add '@available' attribute to enclosing global function}}
  takesConsuming(Opts.self)
  // expected-error@-1 {{'takesConsuming' is only available in}}
  // expected-note@-2 {{add 'if #available' version check}}
}
#endif
