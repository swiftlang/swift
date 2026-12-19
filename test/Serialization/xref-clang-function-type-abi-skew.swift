// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: mkdir -p %t/mod

// REQUIRES: CPU=x86_64

/// The xref near-match tolerates Clang function types that are missing or
/// that spell parameter types differently, but must still reject two Clang
/// function types that differ in an ABI attribute that Swift can't see, such as
/// the calling convention.

/// Build the library against a header whose function pointer uses ms_abi.
// RUN: %target-swift-frontend -emit-module %t/LibWithXRef.swift -I %t/ms \
// RUN:   -use-clang-function-types -module-name LibWithXRef \
// RUN:   -o %t/mod/LibWithXRef.swiftmodule -swift-version 5

/// A client that sees the same calling convention is fine.
// RUN: %target-swift-frontend -c -O %t/Client.swift -I %t/ms -I %t/mod \
// RUN:   -use-clang-function-types -validate-tbd-against-ir=none \
// RUN:   -swift-version 5 -o %t/same.o 2>&1 | %FileCheck %s --check-prefix=SAME --allow-empty

/// A client that sees a different calling convention must not silently resolve
/// the reference to the wrong declaration. The library's search paths are
/// serialized, so remove the original header first.
// RUN: rm -rf %t/ms
// RUN: not %target-swift-frontend -c -O %t/Client.swift -I %t/sysv -I %t/mod \
// RUN:   -use-clang-function-types -validate-tbd-against-ir=none \
// RUN:   -swift-version 5 -o %t/different.o 2>&1 | %FileCheck %s --check-prefix=DIFFERENT

// SAME-NOT: broken by a context change

// DIFFERENT: broken by a context change

//--- ms/module.modulemap
module A {
    header "A.h"
}

//--- ms/A.h
struct S {
    int (__attribute__((ms_abi)) *fp)(struct S *, int);
};

//--- sysv/module.modulemap
module A {
    header "A.h"
}

//--- sysv/A.h
struct S {
    int (__attribute__((sysv_abi)) *fp)(struct S *, int);
};

//--- LibWithXRef.swift
import A

@inlinable
public func bar(_ s: inout S) {
    _ = s.fp
}

//--- Client.swift
import LibWithXRef
import A

public func drive(_ s: inout S) {
    bar(&s)
}
