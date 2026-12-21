// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_Lifetimes
// REQUIRES: std_span

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %t/test.swift -cxx-interoperability-mode=default -I %S/Inputs -Xcc -std=c++20 -emit-module -plugin-path %swift-plugin-dir -strict-memory-safety -enable-experimental-feature Lifetimes -verify
// RUN: env SWIFT_BACKTRACE="" %target-swift-frontend %t/test.swift -cxx-interoperability-mode=default -I %S/Inputs -Xcc -std=c++20 -typecheck -plugin-path %swift-plugin-dir -dump-macro-expansions -enable-experimental-feature Lifetimes 2> %t/expansions.out
// RUN: %diff %t/expansions.out %t/expansions.expected

//--- test.swift
import CxxStdlib
import StdSpan

// cellSpan exposes nonescaping std::span parameters as Span<[Mutable]Cell<T>>.
@_SwiftifyImport(.nonescaping(pointer: .param(1)), .cellSpan(pointer: .param(1)),
                 typeMappings: ["SpanOfInt" : "std.span<__cxxConst<CInt>>"], refAvailability: "")
public func constSpan(_ span: SpanOfInt) {
}

@_SwiftifyImport(.nonescaping(pointer: .param(1)), .cellSpan(pointer: .param(1)),
                 typeMappings: ["MutableSpanOfInt" : "std.span<CInt>"], refAvailability: "")
public func mutableSpan(_ span: MutableSpanOfInt) {
}

// Only the parameters marked cellSpan get cells.
@_SwiftifyImport(.nonescaping(pointer: .param(1)), .cellSpan(pointer: .param(1)),
                 .nonescaping(pointer: .param(2)),
                 typeMappings: ["MutableSpanOfInt" : "std.span<CInt>"], refAvailability: "")
public func mixed(_ span: MutableSpanOfInt, _ secondSpan: MutableSpanOfInt) {
}

//--- expansions.expected
@__swiftmacro_4test9constSpan15_SwiftifyImportfMp_.swift
------------------------------
// cellSpan exposes nonescaping std::span parameters as Span<[Mutable]Cell<T>>.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func constSpan(_ span: Span<Swift::Cell<CInt>>) {
    let _spanPtr = span.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(span)
    }
    return unsafe constSpan(SpanOfInt(UnsafeBufferPointer<CInt>(start: UnsafeRawPointer(_spanPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _spanPtr.count)))
}
------------------------------
@__swiftmacro_4test11mutableSpan15_SwiftifyImportfMp_.swift
------------------------------
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_disfavoredOverload
public func mutableSpan(_ span: Span<Swift::MutableCell<CInt>>) {
    let _spanPtr = span.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(span)
    }
    return unsafe mutableSpan(MutableSpanOfInt(UnsafeMutableBufferPointer<CInt>(start: UnsafeMutableRawPointer(mutating: _spanPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _spanPtr.count)))
}
------------------------------
@__swiftmacro_4test5mixed15_SwiftifyImportfMp_.swift
------------------------------
// Only the parameters marked cellSpan get cells.
/// This is an auto-generated wrapper for safer interop
@_alwaysEmitIntoClient @inline(always) @_lifetime(secondSpan: copy secondSpan) @_disfavoredOverload
public func mixed(_ span: Span<Swift::MutableCell<CInt>>, _ secondSpan: inout MutableSpan<CInt>) {
    let _spanPtr = span.withUnsafeBufferPointer {
        unsafe $0
    }
    defer {
        _fixLifetime(span)
    }
    return secondSpan.withUnsafeMutableBufferPointer { _secondSpanPtr in
      return unsafe mixed(MutableSpanOfInt(UnsafeMutableBufferPointer<CInt>(start: UnsafeMutableRawPointer(mutating: _spanPtr.baseAddress)?.assumingMemoryBound(to: CInt.self), count: _spanPtr.count)), MutableSpanOfInt(_secondSpanPtr))
    }
}
------------------------------
