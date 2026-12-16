// Soundness boundaries for skipping explicitly typed private global
// initializers (rdar://183343273): an inferred `private` global (whose
// initializer determines its type) and a `public` global must still alter the
// interface hash when their initializers change.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -dump-interface-hash \
// RUN:   -primary-file %t/inferred-a.swift 2> %t/inferred-a.hash
// RUN: %target-swift-frontend -dump-interface-hash \
// RUN:   -primary-file %t/inferred-b.swift 2> %t/inferred-b.hash
// Ensure editing an inferred private global's initializer changes the hash.
// RUN: not cmp %t/inferred-a.hash %t/inferred-b.hash

// RUN: %target-swift-frontend -dump-interface-hash \
// RUN:   -primary-file %t/public-a.swift 2> %t/public-a.hash
// RUN: %target-swift-frontend -dump-interface-hash \
// RUN:   -primary-file %t/public-b.swift 2> %t/public-b.hash
// Ensure editing a public global's initializer changes the hash.
// RUN: not cmp %t/public-a.hash %t/public-b.hash

//--- inferred-a.swift
private let inferredFlag = { Int(1) }()
//--- inferred-b.swift
private let inferredFlag = { Int8(1) }()
//--- public-a.swift
public let publicFlag: Bool = { true }()
//--- public-b.swift
public let publicFlag: Bool = { false }()
