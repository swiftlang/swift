// In the module graph, an edit to the body of an `@inlinable` function must
// also change the node of an inlinable function that calls it, and of a
// function whose default argument calls it. A client that inlines the caller,
// or the default argument, also inlines the callee.
// XFAIL: *

// DEFINE: %{args} = -emit-module -module-name A -parse-as-library \
// DEFINE:   -experimental-skip-non-inlinable-function-bodies-without-types

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend %{args} -o %t/callee-before.swiftmodule %t/callee-before.swift
// RUN: %target-swift-frontend %{args} -o %t/callee-after.swiftmodule %t/callee-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/callee-before.swiftmodule --output-filename=%t/callee-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/callee-after.swiftmodule --output-filename=%t/callee-after.yaml
// RUN: cat %t/callee-after.yaml %t/callee-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=caller %s

// RUN: %target-swift-frontend %{args} -o %t/default-argument-before.swiftmodule %t/default-argument-before.swift
// RUN: %target-swift-frontend %{args} -o %t/default-argument-after.swiftmodule %t/default-argument-after.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/default-argument-before.swiftmodule --output-filename=%t/default-argument-before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/default-argument-after.swiftmodule --output-filename=%t/default-argument-after.yaml
// RUN: cat %t/default-argument-after.yaml %t/default-argument-before.yaml | %FileCheck --check-prefix=CHANGED-VALUE -DNAME=fetch %s

// The new graph comes first, so a `CHANGED` check also requires its fingerprint.

// CHANGED-VALUE:      name: [[NAME]]{{$}}
// CHANGED-VALUE-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED-VALUE:      # Fine-grained v0
// CHANGED-VALUE:      name: [[NAME]]{{$}}
// CHANGED-VALUE-NOT:  [[FP]]
// CHANGED-VALUE:      sequenceNumber:

//--- callee-before.swift
@inlinable public func helper() -> Int { 1 }
@inlinable public func caller() -> Int { helper() }

//--- callee-after.swift
@inlinable public func helper() -> Int { 2 }
@inlinable public func caller() -> Int { helper() }

//--- default-argument-before.swift
@inlinable public func defaultLimit() -> Int { 10 }
public func fetch(limit: Int = defaultLimit()) -> Int { limit }

//--- default-argument-after.swift
@inlinable public func defaultLimit() -> Int { 20 }
public func fetch(limit: Int = defaultLimit()) -> Int { limit }
