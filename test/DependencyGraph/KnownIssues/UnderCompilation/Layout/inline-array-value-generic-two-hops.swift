// `Holder` stores `Fixed` (`typealias Fixed = InlineArray<4, Int>`). Changing
// `Fixed` to `InlineArray<8, Int>` doubles `MemoryLayout<Holder>.size`, so
// intra-module two-hop users must recompile. Today `Third` skips
// (rdar://195095593), and cross-module callers rely solely on `Node 0`.
// XFAIL: *

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/Alias-before.swift \
// RUN:   %t/Holder.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Alias-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Alias-after.swift \
// RUN:   %t/Holder.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Alias-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Holder.swift \
// RUN:   %t/Alias-before.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Holder-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Holder.swift \
// RUN:   %t/Alias-after.swift %t/Third.swift \
// RUN:   -emit-reference-dependencies-path %t/Holder-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Third.swift \
// RUN:   %t/Alias-before.swift %t/Holder.swift \
// RUN:   -emit-reference-dependencies-path %t/Third.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Alias-before.swiftdeps %t/Alias-after.swiftdeps \
// RUN:   --candidate %t/Holder-before.swiftdeps %t/Holder-after.swiftdeps \
// RUN:   --users %t/Third.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure growing `InlineArray` via `Fixed` recompiles two-hop `Third`.
// INTRA: {{^}}Third: recompile

//--- Alias-before.swift
@available(SwiftStdlib 6.2, *)
public typealias Fixed = InlineArray<4, Int>
//--- Alias-after.swift
@available(SwiftStdlib 6.2, *)
public typealias Fixed = InlineArray<8, Int>
//--- Holder.swift
@available(SwiftStdlib 6.2, *)
public struct Holder { public var v = Fixed(repeating: 0) }
//--- Third.swift
@available(SwiftStdlib 6.2, *)
public func sz() -> Int { MemoryLayout<Holder>.size }
