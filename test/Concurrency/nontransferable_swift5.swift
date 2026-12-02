// RUN: %target-swift-frontend -typecheck -verify -swift-version 5 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library %s
// RUN: %target-swift-frontend -typecheck -verify -verify-additional-prefix complete- -swift-version 5 -strict-concurrency=complete -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_NontransferableTypes

// Like Sendable diagnostics, diagnostics about non-'Transferable' values are
// warnings before Swift 6. Unlike them, they're never suppressed, whatever the
// concurrency checking.

struct NonTransferable: ~Transferable {
// expected-complete-note@-1 2 {{struct 'NonTransferable' explicitly suppresses conformance to 'Sendable' protocol}}
  func use() {}
}

@MainActor func useOnMain(_: NonTransferable) {}
@MainActor func makeOnMain() -> NonTransferable { NonTransferable() }
@concurrent func useConcurrently(_: NonTransferable) async {}
@preconcurrency @MainActor func preconcurrencyUseOnMain(_: NonTransferable) {}
func runOnMainNonisolated(_: @MainActor @nontransferable () -> Void) {}
func takesSendable(_: @Sendable () -> Void) {}
func takesAutoclosure(_: @autoclosure () -> Void) {}

func send(nt: NonTransferable) async {
  await useOnMain(nt)
  // expected-warning@-1 {{non-'Transferable' type 'NonTransferable' cannot be sent into main actor-isolated context in call to global function 'useOnMain'; this is an error in the Swift 6 language mode}}
  let result = await makeOnMain()
  // expected-warning@-1 {{non-'Transferable' result type 'NonTransferable' cannot be sent from main actor-isolated context in call to global function 'makeOnMain()'; this is an error in the Swift 6 language mode}}
  result.use()
}

@MainActor func exit(nt: NonTransferable) async {
  await useConcurrently(nt)
  // expected-warning@-1 {{non-'Transferable' type 'NonTransferable' cannot exit main actor-isolated context in call to nonisolated global function 'useConcurrently'; this is an error in the Swift 6 language mode}}
}

// The callee isn't a declaration.
func sendThroughFunctionValue(
  _ fns: (use: @MainActor (NonTransferable) -> Void, unused: Int)
) async {
  await fns.use(NonTransferable())
  // expected-warning@-1 {{non-'Transferable' type 'NonTransferable' cannot cross from nonisolated to main actor-isolated context; this is an error in the Swift 6 language mode}}
}

// '@preconcurrency' makes it a warning in Swift 6 too.
func sendToPreconcurrency(nt: NonTransferable) async {
  await preconcurrencyUseOnMain(nt)
  // expected-warning@-1 {{non-'Transferable' type 'NonTransferable' cannot be sent into main actor-isolated context in call to global function 'preconcurrencyUseOnMain'}}
}

func capture(nt: NonTransferable) {
  runOnMainNonisolated { nt.use() }
  // expected-warning@-1 {{capture of 'nt' with non-'Transferable' type 'NonTransferable' in a main actor-isolated closure; this is an error in the Swift 6 language mode}}
  takesSendable { nt.use() }
  // expected-warning@-1 {{'Transferable'-conforming closure cannot capture non-'Transferable' value 'nt'; this is an error in the Swift 6 language mode}}
  // expected-complete-warning@-2 {{capture of 'nt' with non-Sendable type 'NonTransferable' in a '@Sendable' closure; this is an error in the Swift 6 language mode}}
  takesSendable { [nt] in nt.use() }
  // expected-warning@-1 {{capture list entry 'nt' of 'Transferable'-conforming closure has non-'Transferable' type 'NonTransferable'; this is an error in the Swift 6 language mode}}
  // expected-complete-warning@-2 {{capture of 'nt' with non-Sendable type 'NonTransferable' in a '@Sendable' closure; this is an error in the Swift 6 language mode}}
  takesAutoclosure(nt.use())
  // expected-warning@-1 {{'Transferable'-conforming closure cannot capture non-'Transferable' value 'nt'; this is an error in the Swift 6 language mode}}
}

// These stay errors.

func convertChangingIsolation(f: @escaping @nontransferable () -> Void) {
  let _: @MainActor @nontransferable () -> Void = f
  // expected-error@-1 {{converting non-'Transferable' function value of type '@nontransferable () -> Void' to '@MainActor @nontransferable () -> Void' would change its isolation}}
}

func takeSending(_: sending NonTransferable) {}
// expected-error@-1 {{'sending' cannot be applied to non-'Transferable' type 'NonTransferable'}}

func sendableNonTransferable(_: @Sendable @nontransferable () -> Void) {}
// expected-error@-1 {{'@Sendable' attribute is not allowed on non-'Transferable' types}}
