// Making a protocol-extension `makeIterator()` or `makeAsyncIterator()` witness
// `consuming` changes its SIL calling convention (`@in_guaranteed` to `@in`)
// without changing its symbol name. Cross-module `for-in` and `for await`
// callers must recompile, or they crash at runtime. Today both skip.
// Contrast with
// Invalidation/Conformances/protocol-extension-witness-consuming-intra.swift.
// rdar://190894514.
// REQUIRES: concurrency
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %emit-module-deps -module-name A -o %t/before/A.swiftmodule \
// RUN:   %t/Types.swift %t/before/Ext.swift
// RUN: %emit-module-deps -module-name A -o %t/after/A.swiftmodule \
// RUN:   %t/Types.swift %t/after/Ext.swift
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Sync.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Sync.swiftdeps
// RUN: %compile-deps -module-name B -I %t/before \
// RUN:   -primary-file %t/client/Async.swift \
// RUN:   -emit-reference-dependencies-path %t/client-Async.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/before/A.swiftmodule %t/after/A.swiftmodule \
// RUN:   --users %t/client-Sync.swiftdeps %t/client-Async.swiftdeps \
// RUN:   | %FileCheck --check-prefix=CROSS %s

// Ensure `consuming` `makeIterator()` recompiles cross-module `for-in`.
// CROSS: {{^}}client-Sync: recompile
// Ensure `consuming` `makeAsyncIterator()` recompiles cross-module `for await`.
// CROSS: {{^}}client-Async: recompile

//--- Types.swift
public protocol MySeq: Sequence where Element == Int {}
public final class BoxSeq: MySeq {}

public struct MyIter: AsyncIteratorProtocol {
  public mutating func next() async -> Int? { nil }
}
public protocol MyAsyncSeq: AsyncSequence where AsyncIterator == MyIter {}
public final class AsyncBoxSeq: MyAsyncSeq { public init() {} }
//--- before/Ext.swift
extension MySeq {
  public func makeIterator() -> IndexingIterator<[Int]> { [1].makeIterator() }
}
extension MyAsyncSeq {
  public func makeAsyncIterator() -> MyIter { MyIter() }
}
//--- after/Ext.swift
extension MySeq {
  public consuming func makeIterator() -> IndexingIterator<[Int]> {
    [1].makeIterator()
  }
}
extension MyAsyncSeq {
  public consuming func makeAsyncIterator() -> MyIter { MyIter() }
}
//--- client/Sync.swift
import A
func run(_ s: BoxSeq) -> Int {
  var total = 0
  for x in s { total += x }
  return total
}
//--- client/Async.swift
import A
public func use() async { for await _ in AsyncBoxSeq() {} }
