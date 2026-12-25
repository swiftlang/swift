// The initial value of a private global with an explicit type isn't part of
// the interface hash, because no other file can see it.
// rdar://183343273.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -dump-interface-hash -parse-as-library -primary-file %t/a.swift 2> %t/a.hash
// RUN: %target-swift-frontend -dump-interface-hash -parse-as-library -primary-file %t/b.swift 2> %t/b.hash
// RUN: cmp %t/a.hash %t/b.hash

//--- a.swift
private let flag: Bool = { true }()

//--- b.swift
private let flag: Bool = { false }()
