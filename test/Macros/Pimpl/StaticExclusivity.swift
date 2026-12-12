// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// On a value-type owner, modifying a property modifies all of `self`, so
// accesses to two different properties conflict at compile time, unlike
// stored properties. Each pattern is compiled on its own, since a
// type-checking error would stop the SIL diagnostics. Class owners are
// checked at run time (Execution.swift).

// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -verify %t/owner.swift %t/swap-different.swift
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -verify %t/owner.swift %t/both-different.swift
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -verify %t/owner.swift %t/both-same.swift
// RUN: %target-swift-frontend -emit-sil -o /dev/null -plugin-path %swift-plugin-dir -verify %t/owner.swift %t/local-copy.swift

//--- owner.swift
struct Point {
  var storage: UnsafeMutableRawPointer?
}

@Pimpl("storage", valueType: true)
extension Point {
  var a: Int = 0
  var b: Int = 0
}

@inline(never) func both(_ x: inout Int, _ y: inout Int) {
  x += 1
  y += 10
}

//--- swap-different.swift
func swapDifferent(_ p: inout Point) {
  swap(&p.a, &p.b)
  // expected-error@-1 {{overlapping accesses to 'p', but modification requires exclusive access; consider copying to a local variable}}
  // expected-note@-2 {{conflicting access is here}}
}

//--- both-different.swift
func bothDifferent(_ p: inout Point) {
  both(&p.a, &p.b)
  // expected-error@-1 {{overlapping accesses to 'p', but modification requires exclusive access; consider copying to a local variable}}
  // expected-note@-2 {{conflicting access is here}}
}

//--- both-same.swift
func bothSame(_ p: inout Point) {
  both(&p.a, &p.a)
  // expected-error@-1 {{inout writeback to computed property 'a' occurs in multiple arguments to call, introducing invalid aliasing}}
  // expected-note@-2 {{concurrent writeback occurred here}}
}

//--- local-copy.swift
func localCopy(_ p: inout Point) {
  var b = p.b
  swap(&p.a, &b)
  p.b = b
}
