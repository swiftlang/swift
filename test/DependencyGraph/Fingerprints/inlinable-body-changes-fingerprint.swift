// In the module graph, an edit to an `@inlinable` body must change the node
// that clients use: the function's own node, or its type's node for a method,
// also in an extension. Today a function has no fingerprint, and a type's
// fingerprint doesn't cover method bodies. An edit to a body that isn't
// `@inlinable` must change none of these.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-before.swiftmodule %t/before.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-before.swiftmodule --output-filename=%t/before.yaml
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-plain.swiftmodule %t/plain.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-plain.swiftmodule --output-filename=%t/plain.yaml
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-top-level.swiftmodule %t/top-level.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-top-level.swiftmodule --output-filename=%t/top-level.yaml
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-method.swiftmodule %t/method.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-method.swiftmodule --output-filename=%t/method.yaml
// RUN: %target-swift-frontend -emit-module -module-name A -parse-as-library \
// RUN:   -experimental-skip-non-inlinable-function-bodies-without-types \
// RUN:   -o %t/A-extension.swiftmodule %t/extension.swift
// RUN: %swift-dependency-tool --to-yaml --input-filename=%t/A-extension.swiftmodule --output-filename=%t/extension.yaml

// RUN: cat %t/before.yaml %t/plain.yaml | %FileCheck --check-prefix=SAME %s
// RUN: cat %t/before.yaml %t/plain.yaml | %FileCheck --check-prefix=SAME-TYPE -DTYPE=1A3BoxV %s
// RUN: cat %t/before.yaml %t/plain.yaml | %FileCheck --check-prefix=SAME-TYPE -DTYPE=1A8ExtendedV %s
// RUN: cat %t/top-level.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED %s
// RUN: cat %t/method.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED-TYPE -DTYPE=1A3BoxV %s
// RUN: cat %t/extension.yaml %t/before.yaml | %FileCheck --check-prefix=CHANGED-TYPE -DTYPE=1A8ExtendedV %s

// SAME:      name: A{{$}}
// SAME-NEXT: fingerprint: [[MODULE:[0-9a-f]+]]
// SAME:      name: plain{{$}}
// SAME-NEXT: [[LINE:(fingerprint|sequenceNumber): [0-9a-f]+]]
// SAME:      # Fine-grained v0
// SAME:      name: A{{$}}
// SAME-NEXT: fingerprint: [[MODULE]]{{$}}
// SAME:      name: plain{{$}}
// SAME-NEXT: [[LINE]]{{$}}

// SAME-TYPE:      context: [[TYPE]]{{$}}
// SAME-TYPE-NEXT: name: ''
// SAME-TYPE-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// SAME-TYPE:      # Fine-grained v0
// SAME-TYPE:      context: [[TYPE]]{{$}}
// SAME-TYPE-NEXT: name: ''
// SAME-TYPE-NEXT: fingerprint: [[FP]]{{$}}

// CHANGED:      name: inlined{{$}}
// CHANGED-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED:      # Fine-grained v0
// CHANGED:      name: inlined{{$}}
// CHANGED-NOT:  [[FP]]
// CHANGED:      sequenceNumber:

// CHANGED-TYPE:      context: [[TYPE]]{{$}}
// CHANGED-TYPE-NEXT: name: ''
// CHANGED-TYPE-NEXT: fingerprint: [[FP:[0-9a-f]+]]
// CHANGED-TYPE:      # Fine-grained v0
// CHANGED-TYPE:      context: [[TYPE]]{{$}}
// CHANGED-TYPE-NEXT: name: ''
// CHANGED-TYPE-NOT:  [[FP]]
// CHANGED-TYPE:      sequenceNumber:

//--- before.swift
@inlinable public func inlined() -> Int { 1 }
public func plain() -> Int { 1 }

public struct Box {
  public init() {}
  @inlinable public func boxInlined() -> Int { 1 }
  public func boxPlain() -> Int { 1 }
}

public struct Extended { public init() {} }
extension Extended {
  @inlinable public func extensionInlined() -> Int { 1 }
  public func extensionPlain() -> Int { 1 }
}

//--- plain.swift
@inlinable public func inlined() -> Int { 1 }
public func plain() -> Int { 2 }

public struct Box {
  public init() {}
  @inlinable public func boxInlined() -> Int { 1 }
  public func boxPlain() -> Int { 2 }
}

public struct Extended { public init() {} }
extension Extended {
  @inlinable public func extensionInlined() -> Int { 1 }
  public func extensionPlain() -> Int { 2 }
}

//--- top-level.swift
@inlinable public func inlined() -> Int { 2 }
public func plain() -> Int { 1 }

public struct Box {
  public init() {}
  @inlinable public func boxInlined() -> Int { 1 }
  public func boxPlain() -> Int { 1 }
}

public struct Extended { public init() {} }
extension Extended {
  @inlinable public func extensionInlined() -> Int { 1 }
  public func extensionPlain() -> Int { 1 }
}

//--- method.swift
@inlinable public func inlined() -> Int { 1 }
public func plain() -> Int { 1 }

public struct Box {
  public init() {}
  @inlinable public func boxInlined() -> Int { 2 }
  public func boxPlain() -> Int { 1 }
}

public struct Extended { public init() {} }
extension Extended {
  @inlinable public func extensionInlined() -> Int { 1 }
  public func extensionPlain() -> Int { 1 }
}

//--- extension.swift
@inlinable public func inlined() -> Int { 1 }
public func plain() -> Int { 1 }

public struct Box {
  public init() {}
  @inlinable public func boxInlined() -> Int { 1 }
  public func boxPlain() -> Int { 1 }
}

public struct Extended { public init() {} }
extension Extended {
  @inlinable public func extensionInlined() -> Int { 2 }
  public func extensionPlain() -> Int { 1 }
}
