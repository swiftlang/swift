// Adding a private stored property to `Settings` changes its size, so direct
// users must recompile. The edit changes `Settings`'s body fingerprint, so
// this passes without needing `Node 0`.

// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %compile-deps -module-name A -primary-file %t/before/Stored.swift \
// RUN:   %t/Containers.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-before.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/after/Stored.swift \
// RUN:   %t/Containers.swift \
// RUN:   -emit-reference-dependencies-path %t/Stored-after.swiftdeps
// RUN: %compile-deps -module-name A -primary-file %t/Containers.swift \
// RUN:   %t/before/Stored.swift \
// RUN:   -emit-reference-dependencies-path %t/Containers.swiftdeps
// RUN: %invalidated-files \
// RUN:   --edit %t/Stored-before.swiftdeps %t/Stored-after.swiftdeps \
// RUN:   --users %t/Containers.swiftdeps | %FileCheck --check-prefix=INTRA %s

// Ensure adding a private field to `Settings` recompiles `Containers`.
// INTRA: {{^}}Containers: recompile

//--- Containers.swift
public struct StoresSettings { public var settings = Settings() }
//--- before/Stored.swift
public struct Settings { public var a = 0 }
//--- after/Stored.swift
public struct Settings { public var a = 0; private var b = 0 }
