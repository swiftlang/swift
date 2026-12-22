// Inside a module, making a protocol-extension `makeIterator()` `consuming`
// recompiles `for-in` callers on conforming `BoxSeq` because the extension key
// (`USR@fp`) rotates without needing `Node 0`.
// Contrast with the cross-module XFAIL test in KnownIssues/UnderCompilation/
// Semantic/protocol-extension-witness-consuming.swift.
// rdar://190894514.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/before/Ext.swift \
// RUN:   %t/Types.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Ext.swift \
// RUN:   %t/Types.swift %t/Caller.swift \
// RUN:   -emit-reference-dependencies-path %t/Ext-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Caller.swift \
// RUN:   %t/Types.swift %t/before/Ext.swift \
// RUN:   -emit-reference-dependencies-path %t/Caller.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Ext-before.swiftdeps %t/Ext-after.swiftdeps \
// RUN:   --users %t/Caller.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure making `MySeq.makeIterator()` `consuming` recompiles `for-in` users.
// INTRA: {{^}}Caller: recompile

//--- Types.swift
public protocol MySeq: Sequence where Element == Int {}
public final class BoxSeq: MySeq {}
//--- before/Ext.swift
extension MySeq {
  public func makeIterator() -> IndexingIterator<[Int]> { [1].makeIterator() }
}
//--- after/Ext.swift
extension MySeq {
  public consuming func makeIterator() -> IndexingIterator<[Int]> {
    [1].makeIterator()
  }
}
//--- Caller.swift
func sum(_ s: BoxSeq) -> Int {
  var total = 0
  for x in s { total += x }
  return total
}
