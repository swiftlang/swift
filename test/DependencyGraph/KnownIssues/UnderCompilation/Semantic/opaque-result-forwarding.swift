// `Outer.body` forwards `rendered`, an opaque result in another file's
// extension. Under `-enable-batch-mode`, `Decls` embeds `rendered`'s underlying
// type in `Outer.body`'s opaque descriptor, so changing it must recompile
// `Decls`. Today `rendered`'s accessor body is unhashed and `Decls` skips.
// rdar://193673603.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/before/Rendered.swift \
// RUN:   %t/Decls.swift \
// RUN:   -emit-reference-dependencies-path %t/Rendered-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Rendered.swift \
// RUN:   %t/Decls.swift \
// RUN:   -emit-reference-dependencies-path %t/Rendered-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Decls.swift \
// RUN:   %t/before/Rendered.swift \
// RUN:   -emit-reference-dependencies-path %t/Decls.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Rendered-before.swiftdeps %t/Rendered-after.swiftdeps \
// RUN:   --users %t/Decls.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure changing `rendered`'s underlying type recompiles `Decls.swift`.
// INTRA: {{^}}Decls: recompile

//--- Decls.swift
public protocol P {}
public struct Pair<First, Second>: P {
  public var first: First; public var second: Second
}
public struct Outer<First: P, Second: P>: P {
  public var first: First; public var second: Second
  public var body: some P { rendered }
}
//--- before/Rendered.swift
struct ExtraPadding<T>: P { var inner: T; var pad1 = 0; var pad2 = 0 }
extension Outer { var rendered: some P { Pair(first: first, second: second) } }
//--- after/Rendered.swift
struct ExtraPadding<T>: P { var inner: T; var pad1 = 0; var pad2 = 0 }
extension Outer {
  var rendered: some P {
    Pair(first: ExtraPadding(inner: first), second: second)
  }
}
