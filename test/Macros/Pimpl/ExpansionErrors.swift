// REQUIRES: swift_swift_parser
// REQUIRES: swift_feature_PimplMacro

// DEFINE: %{pimpl} = -plugin-path %swift-plugin-dir -enable-experimental-feature PimplMacro
// DEFINE: %{typecheck} = %target-swift-frontend %{pimpl} -typecheck -diagnostic-style llvm
// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Mistakes the macro can't see in the syntax are errors inside the expansion.

// A noncopyable property in a `copyable: true` extension: the error names
// its type.
// RUN: not %{typecheck} %t/noncopyable.swift 2>&1 | %FileCheck %s --check-prefix=NONCOPYABLE
// NONCOPYABLE: error: global function '_pimplCopy' requires that 'Counter' conform to 'Copyable'
// NONCOPYABLE-NOT: error:

// A function type behind a typealias isn't recognized, so it isn't taken
// `@escaping`.
// RUN: not %{typecheck} %t/typealias.swift 2>&1 | %FileCheck %s --check-prefix=TYPEALIAS
// TYPEALIAS: error: 'consuming' cannot be applied to nonescaping closure

// A second `@Pimpl` extension of the same type.
// RUN: not %{typecheck} %t/two-extensions.swift 2>&1 | %FileCheck %s --check-prefix=TWO
// TWO: error: invalid redeclaration of 'PimplStorage'

//--- noncopyable.swift
struct Counter: ~Copyable { var value = 0 }

final class Owner { var pImpl: UnsafeMutableRawPointer? }

@Pimpl(copyable: true)
extension Owner {
  var counter: Counter = Counter()
}

//--- typealias.swift
typealias Callback = () -> Void

final class Owner { var pImpl: UnsafeMutableRawPointer? }

@Pimpl
extension Owner {
  var callback: Callback = {}
}

//--- two-extensions.swift
final class Owner { var pImpl: UnsafeMutableRawPointer? }

@Pimpl
extension Owner {
  var count: Int = 0
}

@Pimpl
extension Owner {
  var name: String = ""
}
