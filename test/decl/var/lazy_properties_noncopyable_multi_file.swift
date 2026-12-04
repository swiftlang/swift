// RUN: not %target-swift-frontend -emit-silgen -primary-file %s %S/Inputs/lazy_properties_noncopyable_multi_file_2.swift 2>&1 | %FileCheck %s

// https://github.com/swiftlang/swift/issues/91226

// The lazy property is declared in a secondary file, so the error has to come
// from computing its implementation info while type-checking this use.

// CHECK: lazy_properties_noncopyable_multi_file_2.swift:4:3: error: 'lazy' cannot be used with non-'Copyable' type 'NC'

func use() {
  var holder = Holder()
  _ = holder.value
}
