// `Outer.body` returns `rendered`, an opaque result declared in an extension in
// another file. The code for `Decls.swift` embeds the underlying type of
// `rendered`, so changing that type must recompile `Decls.swift`. Today the
// member node for `rendered` has no fingerprint, and the change is in an
// accessor body, which no fingerprint covers. So nothing invalidates
// `Decls.swift`, and the program crashes at run time.
// rdar://193673603.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// The graph of each file in module A. The edited file is compiled before and
// after the edit. The other files are compiled against the old sources.
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/before/Rendered.swift %t/Decls.swift %t/Run.swift \
// RUN:   -emit-reference-dependencies-path %t/Rendered-before.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/after/Rendered.swift %t/Decls.swift %t/Run.swift \
// RUN:   -emit-reference-dependencies-path %t/Rendered-after.swiftdeps
// RUN: %target-swift-frontend -typecheck -module-name A -parse-as-library \
// RUN:   -primary-file %t/Decls.swift %t/Run.swift %t/before/Rendered.swift \
// RUN:   -emit-reference-dependencies-path %t/Decls.swiftdeps
// RUN: %{python} %S/Inputs/invalidated-files.py %swift-dependency-tool \
// RUN:   --edit %t/Rendered-before.swiftdeps %t/Rendered-after.swiftdeps \
// RUN:   --users %t/Decls.swiftdeps | %FileCheck --check-prefix=INTRA %s

// INTRA: {{^}}Decls: recompile

//--- Decls.swift
public protocol P {}
public struct Pair<First, Second>: P {
  public var first: First
  public var second: Second
  public init(_ first: First, _ second: Second) {
    self.first = first
    self.second = second
  }
}
public struct Outer<First: P, Second: P>: P {
  public var first: First
  public var second: Second
  public init(first: First, second: Second) {
    self.first = first
    self.second = second
  }
  public var body: some P { rendered }
}
//--- Run.swift
struct Leaf: P { var value: Int }
func run() -> Int {
  let outer = Outer(first: Leaf(value: 1), second: Leaf(value: 2))
  return MemoryLayout.size(ofValue: outer.body)
}
//--- before/Rendered.swift
struct ExtraPadding<T>: P { var inner: T; var pad1 = 0; var pad2 = 0 }
extension Outer {
  var rendered: some P { Pair(first, second) }
}
//--- after/Rendered.swift
struct ExtraPadding<T>: P { var inner: T; var pad1 = 0; var pad2 = 0 }
extension Outer {
  var rendered: some P { Pair(ExtraPadding(inner: first), second) }
}
