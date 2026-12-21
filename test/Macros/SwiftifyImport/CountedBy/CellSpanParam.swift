// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_Lifetimes

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %t%{fs-sep}test.swift -emit-module -plugin-path %swift-plugin-dir -strict-memory-safety -enable-experimental-feature Lifetimes -verify
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t%{fs-sep}test.swift -typecheck -plugin-path %swift-plugin-dir -enable-experimental-feature Lifetimes -dump-macro-expansions 2> %t%{fs-sep}expansions.out
// RUN: %diff %t%{fs-sep}expansions.out %t%{fs-sep}expansions.expected

//--- test.swift
// cellSpan exposes nonescaping countedBy parameters as Span<[Mutable]Cell<T>>.
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), refAvailability: "")
public func mutableParam(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) {
}

// A Cell span parameter takes refAvailability, not spanAvailability.
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)),
                 spanAvailability: "visionOS 1.0, tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4",
                 refAvailability: "tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4")
public func constParam(_ p: UnsafePointer<CInt>, _ len: CInt) {
}

@_SwiftifyImport(.countedByOrNull(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), nullableAsEmptySpan: true, refAvailability: "")
public func nullable(_ p: UnsafeMutablePointer<CInt>?, _ len: CInt) {
}

@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), nullableAsEmptySpan: true, refAvailability: "")
public func nullableAsEmpty(_ p: UnsafePointer<CInt>?, _ len: CInt) {
}

@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), nullableAsEmptySpan: true, refAvailability: "")
public func nullUnspecified(_ p: UnsafeMutablePointer<CInt>!, _ len: CInt) {
}

// Only the parameters marked cellSpan get cells, and the count is still checked.
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)),
                 .countedBy(pointer: .param(2), count: "len"), .nonescaping(pointer: .param(2)),
                 refAvailability: "")
public func mixed(_ p: UnsafeMutablePointer<CInt>, _ q: UnsafeMutablePointer<CInt>, _ len: CInt) {
}

@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len * 2"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), refAvailability: "")
public func compoundCount(_ p: UnsafeMutablePointer<CInt>, _ len: CInt) {
}

// A return value without bounds info is unaffected.
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), refAvailability: "")
public func returnsInt(_ p: UnsafePointer<CInt>, _ len: CInt) -> CInt {
  0
}

// Without nullableAsEmptySpan, an Optional pointer becomes an Optional span.
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), refAvailability: "")
public func nullableLegacy(_ p: UnsafeMutablePointer<CInt>?, _ len: CInt) {
}

// Function types need parentheses before `.self`.
@_SwiftifyImport(.countedBy(pointer: .param(1), count: "len"), .nonescaping(pointer: .param(1)),
                 .cellSpan(pointer: .param(1)), refAvailability: "")
public func functionPointers(_ p: UnsafeMutablePointer<@convention(c) () -> Void>, _ len: CInt) {
}

//--- expansions.expected
@__swiftmacro_4test12mutableParam15_SwiftifyImportfMp_.swift
------------------------------
// cellSpan exposes nonescaping countedBy parameters as Span<[Mutable]Cell<T>>.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func mutableParam(_ p: Span<Swift::MutableCell<CInt>>) {
    let len = CInt(exactly: p.count)!
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe mutableParam(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress!).assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test10constParam15_SwiftifyImportfMp_.swift
------------------------------
// A Cell span parameter takes refAvailability, not spanAvailability.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @available(tvOS 12.2, watchOS 5.2, iOS 12.2, macOS 10.14.4, *) @_disfavoredOverload
public func constParam(_ p: Span<Swift::Cell<CInt>>) {
    let len = CInt(exactly: p.count)!
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe constParam(UnsafeRawPointer(_pPtr.baseAddress!).assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test8nullable15_SwiftifyImportfMp_.swift
------------------------------
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func nullable(_ p: Span<Swift::MutableCell<CInt>>?) {
    let len = CInt(exactly: p?.count ?? 0)!
    let _pPtr = p?.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe nullable(UnsafeMutableRawPointer(mutating: _pPtr?.baseAddress)?.assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test15nullableAsEmpty15_SwiftifyImportfMp_.swift
------------------------------
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func nullableAsEmpty(_ p: Span<Swift::Cell<CInt>>) {
    let len = CInt(exactly: p.count)!
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe nullableAsEmpty(UnsafeRawPointer(_pPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test15nullUnspecified15_SwiftifyImportfMp_.swift
------------------------------
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func nullUnspecified(_ p: Span<Swift::MutableCell<CInt>>) {
    let len = CInt(exactly: p.count)!
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe nullUnspecified(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test5mixed15_SwiftifyImportfMp_.swift
------------------------------
// Only the parameters marked cellSpan get cells, and the count is still checked.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_lifetime(q: copy q) @_disfavoredOverload
public func mixed(_ p: Span<Swift::MutableCell<CInt>>, _ q: inout MutableSpan<CInt>) {
    let len = CInt(exactly: q.count)!
    if p.count != len {
      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {
        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {
          fatalError("bounds check failure in \(function): expected \(expected) but got \(actual)")
        }
        _fail("mixed", expected, actual)
      }
      _boundsCheckFailure(len, p.count)
    }
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    let _qPtr = q.withUnsafeMutableBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(q)
    }
    return unsafe mixed(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress!).assumingMemoryBound(to: CInt.self), _qPtr.baseAddress!, len)
}
------------------------------
@__swiftmacro_4test13compoundCount15_SwiftifyImportfMp_.swift
------------------------------
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func compoundCount(_ p: Span<Swift::MutableCell<CInt>>, _ len: CInt) {
    if p.count != len * 2 {
      @inline(never) func _boundsCheckFailure<E: BinaryInteger, A: BinaryInteger>(_ expected: E, _ actual: A) -> Never {
        @inline(never) func _fail(_ function: StaticString, _ expected: E, _ actual: A) -> Never {
          fatalError("bounds check failure in \(function): expected \(expected) but got \(actual)")
        }
        _fail("compoundCount", expected, actual)
      }
      _boundsCheckFailure(len * 2, p.count)
    }
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe compoundCount(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress!).assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test10returnsInt15_SwiftifyImportfMp_.swift
------------------------------
// A return value without bounds info is unaffected.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func returnsInt(_ p: Span<Swift::Cell<CInt>>) -> CInt {
    let len = CInt(exactly: p.count)!
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe returnsInt(UnsafeRawPointer(_pPtr.baseAddress!).assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test14nullableLegacy15_SwiftifyImportfMp_.swift
------------------------------
// Without nullableAsEmptySpan, an Optional pointer becomes an Optional span.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func nullableLegacy(_ p: Span<Swift::MutableCell<CInt>>?) {
    let len = CInt(exactly: p?.count ?? 0)!
    let _pPtr = p?.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe nullableLegacy(UnsafeMutableRawPointer(mutating: _pPtr?.baseAddress)?.assumingMemoryBound(to: CInt.self), len)
}
------------------------------
@__swiftmacro_4test16functionPointers15_SwiftifyImportfMp_.swift
------------------------------
// Function types need parentheses before `.self`.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func functionPointers(_ p: Span<Swift::MutableCell<@convention(c) () -> Void>>) {
    let len = CInt(exactly: p.count)!
    let _pPtr = p.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(p)
    }
    return unsafe functionPointers(UnsafeMutableRawPointer(mutating: _pPtr.baseAddress!).assumingMemoryBound(to: (@convention(c) () -> Void).self), len)
}
------------------------------
