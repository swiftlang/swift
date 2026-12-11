// RUN: %target-swift-frontend -disable-experimental-parser-round-trip -enable-experimental-feature BuiltinModule -typecheck -verify %s

// REQUIRES: swift_feature_BuiltinModule

import Builtin

func a(x: Builtin.Int<64>) -> Builtin.Int64 {
    return x
}

func b(x: Builtin.Int<42>) -> Builtin.Int43 {
    return x // expected-error{{failed to produce diagnostic for expression; please submit a bug report (https://swift.org/contributing/#reporting-bugs)}}
}

func c<T>(x: Builtin.Int<T>) {} // expected-error{{invalid generic arguments to builtin type 'Builtin.Int'}}

// TODO: implement support for dependent-width integer types
func d<let N: Int>(x: Builtin.Int<N>) -> Builtin.Int<N> { // expected-error 2 {{invalid generic arguments to builtin type 'Builtin.Int'}}
    return x
}
