// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend                                      \
// RUN:     %t/Library.swift                                        \
// RUN:     -emit-module                                            \
// RUN:     -module-name Library                                    \
// RUN:     -emit-module-path %t/Library.swiftmodule

// RUN: %target-swift-frontend                                      \
// RUN:     %t/Downstream.swift                                     \
// RUN:     -emit-sil -verify                                       \
// RUN:     -sil-verify-all                                         \
// RUN:     -I %t

//--- Library.swift

public struct Source: ~Copyable {
    public init() {}
}

public struct NonFrozenWrapper: ~Copyable {
    public var source: Source
    public init(source: consuming Source) { self.source = source }
}

//--- Downstream.swift

import Library

func take<T: ~Copyable>(_ x: consuming T) {}

func partialConsumeThroughOptional(_ x: consuming NonFrozenWrapper?) {
    take(x?.source) // expected-error {{cannot partially consume 'x!' of non-frozen type 'NonFrozenWrapper' imported from 'Library'}}
}
// RUN: %target-swift-frontend -enable-sil-opaque-values %t/Library.swift -emit-module -module-name Library -emit-module-path %t/Library.swiftmodule
// RUN: %target-swift-frontend -enable-sil-opaque-values %t/Downstream.swift -emit-sil -verify -sil-verify-all -I %t
