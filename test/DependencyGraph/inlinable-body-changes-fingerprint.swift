// In the module graph, an edit to the body of an `@inlinable` function must
// change its fingerprint, because a client can inline the body. Today the
// function has no fingerprint. An edit to the body of a function that isn't
// `@inlinable` must change neither the module's fingerprint nor the
// function's node, because no client can see the body.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/before.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-plain.swiftmodule %t/plain.swift
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-inlinable.swiftmodule %t/inlinable.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/before.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-plain.swiftmodule --output-filename=%t/plain.yaml
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-inlinable.swiftmodule --output-filename=%t/inlinable.yaml
// RUN: cat %t/before.yaml %t/plain.yaml | %FileCheck --check-prefix=SAME %s
// RUN: cat %t/inlinable.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED %s

// SAME:      name: A{{$}}
// SAME-NEXT: fingerprint: [[MODULE:[0-9a-f]+]]
// SAME:      name: plain{{$}}
// SAME-NEXT: [[LINE:(fingerprint|sequenceNumber): [0-9a-f]+]]
// SAME:      # Fine-grained v0
// SAME:      name: A{{$}}
// SAME-NEXT: fingerprint: [[MODULE]]{{$}}
// SAME:      name: plain{{$}}
// SAME-NEXT: [[LINE]]{{$}}

// CHANGED:      name: inlined{{$}}
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      name: inlined{{$}}
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

//--- before.swift
@inlinable public func inlined() -> Int { 1 }
public func plain() -> Int { 1 }

//--- plain.swift
@inlinable public func inlined() -> Int { 1 }
public func plain() -> Int { 2 }

//--- inlinable.swift
@inlinable public func inlined() -> Int { 2 }
public func plain() -> Int { 1 }
