// RUN: %empty-directory(%t)
// RUN: split-file %s %t
// RUN: %target-swift-frontend -swift-version 5 -enable-upcoming-feature NonisolatedNonsendingByDefault -emit-module -module-name Library %t/Library.swift -o %t/Library.swiftmodule
// RUN: %target-swift-frontend -swift-version 5 -I %t -emit-sil -o /dev/null -verify %t/Client.swift

//--- Library.swift
public func inherited() async {}

//--- Client.swift
import Library

@_unsafeInheritExecutor
func caller() async { // expected-warning {{'@_unsafeInheritExecutor' is deprecated}}
  await inherited() // expected-error {{cannot call a nonisolated(nonsending) function from an '@_unsafeInheritExecutor' function without known isolation}}
}
