// RUN: %target-swift-frontend -emit-ir %s -enable-experimental-feature Embedded

// REQUIRES: swift_feature_Embedded

// Failed with: (hasValidSignatureForEmbedded(f)), function addLazyFunction at GenDecl.cpp:1549.
// because the deinit was not properly virtualized, because isNoncopyable() would return false,
// because lookupConformance() didn't handle the fact that Builtin.FixedArray conforms to
// Copyable only conditionally.

struct Generic<T>: ~Copyable {
    var t: T
    deinit {}
}

struct Container: ~Copyable {
    var foo: InlineArray<4, Generic<Int>?> = .init({ _ in nil })
    deinit {}
}

