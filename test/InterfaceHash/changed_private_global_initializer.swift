// The file's interface hash covers the initial value of a global, even a
// private one, because the initializer is at file scope. So a change to the
// value changes the module's fingerprint, and every declaration that has an
// arc from the module's source-file node is invalidated.
// rdar://183343273.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -dump-interface-hash -primary-file %t/a.swift 2> %t/a.hash
// RUN: %target-swift-frontend -dump-interface-hash -primary-file %t/b.swift 2> %t/b.hash
// RUN: not cmp %t/a.hash %t/b.hash

//--- a.swift
private let flag: Bool = { true }()

//--- b.swift
private let flag: Bool = { false }()
