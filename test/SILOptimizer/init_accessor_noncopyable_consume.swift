// RUN: %empty-directory(%t)
// RUN: split-file %S/init_accessor_noncopyable.swift %t
// RUN: not %target-swift-frontend -emit-sil -module-name m %t/consume.swift -o /dev/null 2>&1 | %FileCheck %t/consume.swift
// RUN: not %target-swift-frontend -emit-sil -module-name m -enable-sil-opaque-values %t/consume.swift -o /dev/null 2>&1 | %FileCheck %t/consume.swift

// XFAIL: *
// Consuming an `initializes` property inside the init accessor body, without
// reinitializing it, must be diagnosed. Today it isn't: the body passes DI
// and the move checker, and the compiler then aborts in the memory lifetime
// verifier, because SILGen doesn't mark the `[out]` storage as a noncopyable
// value. `not` (without `--crash`) requires a clean failure with a
// diagnostic.
