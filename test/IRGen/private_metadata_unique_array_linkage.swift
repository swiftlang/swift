// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -primary-file %t/User.swift %t/Container.swift -module-name main -emit-ir -o - | %FileCheck %s

// Regression test for https://github.com/swiftlang/swift/issues/94833.
//
// A private type's nominal type descriptor may need to be referenced from a
// different source file than the one that declares it when the private type is
// used as a generic argument of a noncopyable type whose destroy is outlined.
// Without external-but-hidden linkage for that reference, IRGen emits an
// internal-linkage declaration with no body, which the LLVM verifier rejects
// with "Global is external, but doesn't have external or weak linkage!".
//
// UniqueArray is frozen and has no deinit of its own, so destroying it reaches
// the deinit of its _RigidArray storage and needs Element's metadata.

//--- Container.swift
private struct Element {}

struct Container: ~Copyable {
  private var storage = UniqueArray<Element>()
}

//--- User.swift
func consume(_ container: consuming Container) {}

// CHECK: @"$s4main7Element{{.*}}LLV{{M?[Nn]}}" = external hidden global %swift.type
