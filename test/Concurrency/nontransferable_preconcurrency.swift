// RUN: %empty-directory(%t)
// RUN: split-file %s %t

// RUN: %target-swift-frontend -emit-module -o %t/Lib.swiftmodule %t/Lib.swift -module-name Lib -swift-version 6 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library
// RUN: %target-swift-frontend -emit-module -o %t/Swift5Lib.swiftmodule %t/Swift5Lib.swift -module-name Swift5Lib -swift-version 5 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated -I %t %t/preconcurrency_import.swift -swift-version 6 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library
// RUN: %target-swift-frontend -typecheck -verify -verify-ignore-unrelated -I %t %t/import.swift -swift-version 6 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library

// REQUIRES: concurrency
// REQUIRES: swift_feature_NontransferableTypes

//--- Lib.swift
public struct NonTransferable: ~Transferable {
  public init() {}
  public func use() {}
}

open class NonTransferableClass: ~Transferable {
  public init() {}
}

public actor Storage {
  public var nt = NonTransferable()
  public init() {}
}

//--- Swift5Lib.swift
public struct Swift5NonTransferable: ~Transferable {
  public init() {}
  public func use() {}
}

//--- preconcurrency_import.swift
@preconcurrency import Lib
@preconcurrency import Swift5Lib

struct LocalNonTransferable: ~Transferable {
  func use() {}
}

// This module suppresses 'Transferable' on the wrapper.
struct LocalWrapper: ~Transferable {
  var nt: NonTransferable
}

// The subclass is non-'Transferable' because of its superclass.
final class Subclass: NonTransferableClass {}

final class NonTransferableSubclass: NonTransferableClass, ~Transferable {}

struct Box<T: ~Transferable>: ~Transferable {
  var t: T
}

extension Box: Transferable where T: Transferable {}

@MainActor func useOnMain(_: NonTransferable) {}
@MainActor func useSwift5OnMain(_: Swift5NonTransferable) {}
@MainActor func useTupleOnMain(_: (Int, NonTransferable)) {}
@MainActor func useBoxOnMain(_: Box<NonTransferable>) {}
@MainActor func useLocalOnMain(_: LocalNonTransferable) {}
@MainActor func useLocalWrapperOnMain(_: LocalWrapper) {}
@MainActor func useSubclassOnMain(_: Subclass) {}
@MainActor func useNonTransferableSubclassOnMain(_: NonTransferableSubclass) {}
@MainActor func makeOnMain() -> NonTransferable { NonTransferable() }
func runOnMainNonisolated(_: @MainActor @nontransferable () -> Void) {}
func takesSendable(_: @Sendable () -> Void) {}
func takesAutoclosure(_: @autoclosure () -> Void) {}

func send(nt: NonTransferable, nt5: Swift5NonTransferable,
          local: LocalNonTransferable) async {
  await useOnMain(nt)
  // expected-warning@-1 {{non-'Transferable' type 'NonTransferable' cannot be sent into main actor-isolated context in call to global function 'useOnMain'}}
  await useSwift5OnMain(nt5)
  // expected-warning@-1 {{non-'Transferable' type 'Swift5NonTransferable' cannot be sent into main actor-isolated context in call to global function 'useSwift5OnMain'}}
  await useTupleOnMain((0, NonTransferable()))
  // expected-warning@-1 {{non-'Transferable' type '(Int, NonTransferable)' cannot be sent into main actor-isolated context in call to global function 'useTupleOnMain'}}
  await useBoxOnMain(Box(t: NonTransferable()))
  // expected-warning@-1 {{non-'Transferable' type 'Box<NonTransferable>' cannot be sent into main actor-isolated context in call to global function 'useBoxOnMain'}}
  await useSubclassOnMain(Subclass())
  // expected-warning@-1 {{non-'Transferable' type 'Subclass' cannot be sent into main actor-isolated context in call to global function 'useSubclassOnMain'}}
  let result = await makeOnMain()
  // expected-warning@-1 {{non-'Transferable' result type 'NonTransferable' cannot be sent from main actor-isolated context in call to global function 'makeOnMain()'}}
  result.use()

  await useLocalOnMain(local)
  // expected-error@-1 {{non-'Transferable' type 'LocalNonTransferable' cannot be sent into main actor-isolated context in call to global function 'useLocalOnMain'}}
  await useLocalWrapperOnMain(LocalWrapper(nt: NonTransferable()))
  // expected-error@-1 {{non-'Transferable' type 'LocalWrapper' cannot be sent into main actor-isolated context in call to global function 'useLocalWrapperOnMain'}}
  await useNonTransferableSubclassOnMain(NonTransferableSubclass())
  // expected-error@-1 {{non-'Transferable' type 'NonTransferableSubclass' cannot be sent into main actor-isolated context in call to global function 'useNonTransferableSubclassOnMain'}}
}

func capture(nt: NonTransferable, nt5: Swift5NonTransferable,
             local: LocalNonTransferable) {
  runOnMainNonisolated { nt.use() }
  // expected-warning@-1 {{capture of 'nt' with non-'Transferable' type 'NonTransferable' in a main actor-isolated closure}}
  runOnMainNonisolated { local.use() }
  // expected-error@-1 {{capture of 'local' with non-'Transferable' type 'LocalNonTransferable' in a main actor-isolated closure}}

  takesSendable { nt.use() }
  // expected-warning@-1 {{'Transferable'-conforming closure cannot capture non-'Transferable' value 'nt'}}
  // expected-warning@-2 {{capture of 'nt' with non-Sendable type 'NonTransferable' in a '@Sendable' closure}}
  takesSendable { [nt] in nt.use() }
  // expected-warning@-1 {{capture list entry 'nt' of 'Transferable'-conforming closure has non-'Transferable' type 'NonTransferable'}}
  // expected-warning@-2 {{capture of 'nt' with non-Sendable type 'NonTransferable' in a '@Sendable' closure}}
  takesAutoclosure(nt.use())
  // expected-warning@-1 {{'Transferable'-conforming closure cannot capture non-'Transferable' value 'nt'}}
}

// A conversion that changes the isolation of a non-'Transferable' function value
// is never downgraded.
func convertCapturingFunction(nt: NonTransferable) async {
  let f: @nontransferable () -> Void = { nt.use() }
  let g: @MainActor @nontransferable () -> Void = f
  // expected-error@-1 {{converting non-'Transferable' function value of type '@nontransferable () -> Void' to '@MainActor @nontransferable () -> Void' would change its isolation}}
  await g()
}

// A 'sending' value of a non-'Transferable' type can never be used.
func takeSending(_: sending NonTransferable) {}
// expected-error@-1 {{'sending' cannot be applied to non-'Transferable' type 'NonTransferable'}}

// Sendable diagnostics about non-'Transferable' types are downgraded as well.
func readStorage(storage: Storage) async {
  let nt = await storage.nt
  // expected-warning@-1 {{non-Sendable type 'NonTransferable' of property 'nt' cannot exit actor-isolated context}}
  nt.use()
}

//--- import.swift
import Lib

@MainActor func useOnMain(_: NonTransferable) {}
func runOnMainNonisolated(_: @MainActor @nontransferable () -> Void) {}

func withoutPreconcurrencyImport(nt: NonTransferable) async {
  await useOnMain(nt)
  // expected-error@-1 {{non-'Transferable' type 'NonTransferable' cannot be sent into main actor-isolated context in call to global function 'useOnMain'}}
  runOnMainNonisolated { nt.use() }
  // expected-error@-1 {{capture of 'nt' with non-'Transferable' type 'NonTransferable' in a main actor-isolated closure}}
}
