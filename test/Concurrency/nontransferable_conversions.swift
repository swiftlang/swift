// RUN: %target-swift-frontend -typecheck -verify -verify-additional-prefix swift6- -swift-version 6 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library %s
// RUN: %target-swift-frontend -typecheck -verify -verify-additional-prefix swift5- -swift-version 5 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library %s
// RUN: %target-swift-frontend -typecheck -verify -verify-additional-prefix swift5- -swift-version 5 -strict-concurrency=complete -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library %s
// RUN: %target-swift-frontend -emit-sil -o /dev/null -verify -verify-additional-prefix swift5- -swift-version 5 -target %target-swift-5.1-abi-triple -enable-experimental-feature NontransferableTypes -parse-as-library %s

// REQUIRES: concurrency
// REQUIRES: swift_feature_NontransferableTypes

// Like a conversion of a non-Sendable function to a '@Sendable' type, a
// conversion of a non-'Transferable' function to a 'Transferable' type is a
// warning before Swift 6, and in calls to '@preconcurrency' declarations.
// But it's never suppressed.

struct NonTransferable: ~Transferable {
  func use() {}
}

func takesTransferable(_: () -> Void) {}
func takesEscapingTransferable(_: @escaping () -> Void) {}
@preconcurrency func preconcurrencyTakesEscaping(_: @escaping () -> Void) {}

func convertInferredClosures(nt: NonTransferable) {
  takesTransferable { nt.use() }
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  takesEscapingTransferable { nt.use() }
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  takesEscapingTransferable { [nt] in nt.use() }
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  takesEscapingTransferable { nt.use(); nt.use() }
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
  let fn: () -> Void = { nt.use() }
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
  fn()
}

// The non-throwing overload is still preferred. The closure is isolated to the
// main actor, like its context, so the capture doesn't cross an isolation
// boundary.
@MainActor func convertInferredTaskClosure() {
  let nt = NonTransferable()
  Task { nt.use() }
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '@isolated(any) () async -> ()'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '@isolated(any) () async -> ()'}}
}

func convertFunctionValues(nt: NonTransferable,
                           ntFn: @escaping @nontransferable () -> Void) {
  takesEscapingTransferable(ntFn)
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
  let inferred = { nt.use() }
  takesEscapingTransferable(inferred)
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  let _: () -> Void = nt.use
  // expected-swift6-error@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  // expected-swift5-warning@-2 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
}

func convertForPreconcurrencyCallee(nt: NonTransferable,
                                    ntFn: @escaping @nontransferable () -> Void) {
  preconcurrencyTakesEscaping { nt.use() }
  // expected-warning@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> ()' to 'Transferable' function type '() -> Void'}}
  preconcurrencyTakesEscaping(ntFn)
  // expected-warning@-1 {{invalid conversion from non-'Transferable' function of type '@nontransferable () -> Void' to 'Transferable' function type '() -> Void'}}
}
