// REQUIRES: swift_swift_parser

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// Mistakes the macro can't see in the syntax are errors inside the expansion.

// A non-optional pointer property: one error, from `_pimplTake`.
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/non-optional.swift 2>&1 | %FileCheck --check-prefix=NONOPTIONAL %s
// NONOPTIONAL-NOT: {{error|warning}}:
// NONOPTIONAL: error: '_pimplTake' is unavailable: '@Pimpl' requires the property that holds the storage to be 'UnsafeMutableRawPointer?' or 'UnsafeMutableRawPointer!'
// NONOPTIONAL-NOT: {{error|warning}}:

// A function type behind a typealias isn't recognized, so it isn't taken
// `@escaping`.
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/typealias.swift 2>&1 | %FileCheck --check-prefix=TYPEALIAS %s
// TYPEALIAS: error: 'consuming' cannot be applied to nonescaping closure

// A second `@Pimpl` extension of the same type.
// RUN: not %target-swift-frontend -typecheck -diagnostic-style llvm -plugin-path %swift-plugin-dir %t/two-extensions.swift 2>&1 | %FileCheck --check-prefix=TWO %s
// TWO: error: invalid redeclaration of 'PimplStorage'

//--- non-optional.swift
final class Owner {
  var storage: UnsafeMutableRawPointer
  init() { storage = unsafe Owner.allocatePimpl() }
}

@Pimpl("storage")
extension Owner {
  var count: Int = 0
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
