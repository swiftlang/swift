// RUN: %target-swift-frontend -disable-experimental-parser-round-trip -target %target-swift-6.2-abi-triple -enable-experimental-feature BuiltinModule -typecheck -verify %s

// REQUIRES: swift_feature_BuiltinModule

import Builtin

func a<let N: Int, T>(x: Builtin.FixedArray<N, T>) -> Builtin.FixedArray<N, T> {
    return x
}

func b<T, let N: Int>(x: Builtin.FixedArray<T, N>) -> Builtin.FixedArray<T, N> { // expected-error 2 {{invalid generic arguments to builtin type 'Builtin.FixedArray'}}
    return x
}

func c(x: Builtin.FixedArray<4, Int>) {}

func d(x: Builtin.FixedArray<4, 4>) {} // expected-error{{invalid generic arguments to builtin type 'Builtin.FixedArray'}}
func e(x: Builtin.FixedArray<Int, Int>) {} // expected-error{{invalid generic arguments to builtin type 'Builtin.FixedArray'}}
func f(x: Builtin.FixedArray<Int, 4>) {} // expected-error{{invalid generic arguments to builtin type 'Builtin.FixedArray'}}

struct CopyableContainingNoncopyableVector<T: ~Copyable>: Copyable {
    var x: Builtin.FixedArray<4, T> // expected-error{{stored property 'x' of 'Copyable'-conforming generic struct 'CopyableContainingNoncopyableVector' has non-'Copyable' type 'Builtin.FixedArray<4, T>'}}
}

struct CopyableContainingCopyableVector<T>: Copyable {
    var x: Builtin.FixedArray<4, T>
}

struct MyVector<let N: Int, T: ~Copyable>: ~Copyable {
    var storage: Builtin.FixedArray<N, T>
}
extension MyVector: Copyable where T: Copyable {}
extension MyVector: BitwiseCopyable where T: BitwiseCopyable {}

struct BitwiseCopyableVector<T: BitwiseCopyable>: BitwiseCopyable {
    var x: Builtin.FixedArray<4, T>
}

struct NonBitwiseCopyableVector<T>: BitwiseCopyable {
    var x: Builtin.FixedArray<4, T> // expected-error{{stored property 'x' of 'BitwiseCopyable'-conforming generic struct 'NonBitwiseCopyableVector' has non-bitwise-copyable type 'Builtin.FixedArray<4, T>'}}
}

